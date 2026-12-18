/* hyd_app_sdl.c - run an interactive Hydrangea app in an SDL2 window.
 *
 * Usage: app [--size=WxH] [--scale=K] [--title=TEXT]
 *   --size   requested framebuffer size, passed to the program as
 *            width/height (default 640x480)
 *   --scale  initial window scale (default 1)
 *   --title  window title
 *
 * Keys handled by the host (the program sees only the mouse):
 *   Space      pause / resume (time and step stop; view keeps rendering)
 *   R          reset: release the state and call init again
 *   S          save the current frame as hydrangea_frame_NNNN.ppm
 *   1 / 2 / 4  window scale
 *   Q / Esc    quit
 *
 * Mouse coordinates are mapped from the window to the requested framebuffer
 * size (the program's width/height), whatever the size of the frame shown.
 */
#include "hyd_app.h"

#include <SDL.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static const char* arg_value(const char* arg, const char* name) {
    size_t len = strlen(name);
    return strncmp(arg, name, len) == 0 ? arg + len : NULL;
}

static void save_ppm(const hyd_app_frame_t* f, int n) {
    char path[64];
    snprintf(path, sizeof path, "hydrangea_frame_%04d.ppm", n);
    FILE* fp = fopen(path, "wb");
    if (!fp) {
        perror(path);
        return;
    }
    fprintf(fp, "P6\n%lld %lld\n255\n", (long long)f->width, (long long)f->height);
    for (int64_t i = 0; i < f->width * f->height; i++) {
        uint32_t p = f->pixels[i];
        unsigned char rgb[3] = { (unsigned char)(p >> 16), (unsigned char)(p >> 8), (unsigned char)p };
        fwrite(rgb, 1, 3, fp);
    }
    fclose(fp);
    printf("saved %s\n", path);
}

int main(int argc, char** argv) {
    long width = 640, height = 480;
    int scale = 1;
    const char* title = "Hydrangea";
    for (int i = 1; i < argc; i++) {
        const char* v;
        if ((v = arg_value(argv[i], "--size="))) {
            if (sscanf(v, "%ldx%ld", &width, &height) != 2 || width <= 0 || height <= 0) {
                fprintf(stderr, "bad --size, expected WxH: %s\n", v);
                return 2;
            }
        } else if ((v = arg_value(argv[i], "--scale="))) {
            scale = atoi(v) > 0 ? atoi(v) : 1;
        } else if ((v = arg_value(argv[i], "--title="))) {
            title = v;
        } else {
            fprintf(stderr, "unknown argument: %s\n", argv[i]);
            return 2;
        }
    }

    if (SDL_Init(SDL_INIT_VIDEO) != 0) {
        fprintf(stderr, "SDL_Init: %s\n", SDL_GetError());
        return 1;
    }
    SDL_Window* window = SDL_CreateWindow(title, SDL_WINDOWPOS_CENTERED, SDL_WINDOWPOS_CENTERED,
                                          (int)width * scale, (int)height * scale,
                                          SDL_WINDOW_RESIZABLE | SDL_WINDOW_ALLOW_HIGHDPI);
    if (!window) {
        fprintf(stderr, "SDL_CreateWindow: %s\n", SDL_GetError());
        SDL_Quit();
        return 1;
    }
    SDL_Renderer* renderer = SDL_CreateRenderer(window, -1,
                                                SDL_RENDERER_ACCELERATED | SDL_RENDERER_PRESENTVSYNC);
    if (!renderer) {
        fprintf(stderr, "SDL_CreateRenderer: %s\n", SDL_GetError());
        SDL_DestroyWindow(window);
        SDL_Quit();
        return 1;
    }

    SDL_Texture* texture = NULL;
    int64_t tex_w = 0, tex_h = 0;

    hyd_app_input_t in;
    memset(&in, 0, sizeof in);
    in.width = width;
    in.height = height;

    hyd_app_frame_t frame;
    memset(&frame, 0, sizeof frame);

    void* state = hyd_app_init(&in);
    const Uint64 freq = SDL_GetPerformanceFrequency();
    Uint64 last = SDL_GetPerformanceCounter();
    Uint64 fps_start = last;
    int fps_frames = 0, saved = 0, paused = 0, running = 1, first = 1;
    double sim_time = 0.0, fps = 0.0;
    int64_t frame_no = 0;

    while (running) {
        in.mouse_pressed = 0;
        int reset = 0, save = 0;
        SDL_Event ev;
        while (SDL_PollEvent(&ev)) {
            switch (ev.type) {
            case SDL_QUIT:
                running = 0;
                break;
            case SDL_KEYDOWN:
                switch (ev.key.keysym.sym) {
                case SDLK_q:
                case SDLK_ESCAPE: running = 0; break;
                case SDLK_SPACE: paused = !paused; break;
                case SDLK_r: reset = 1; break;
                case SDLK_s: save = 1; break;
                case SDLK_1: case SDLK_2: case SDLK_4:
                    scale = ev.key.keysym.sym == SDLK_1 ? 1 : ev.key.keysym.sym == SDLK_2 ? 2 : 4;
                    SDL_SetWindowSize(window, (int)(tex_w ? tex_w : width) * scale,
                                      (int)(tex_h ? tex_h : height) * scale);
                    break;
                default: break;
                }
                break;
            case SDL_MOUSEBUTTONDOWN:
                if (ev.button.button == SDL_BUTTON_LEFT) {
                    in.mouse_down = 1;
                    in.mouse_pressed = 1;
                }
                break;
            case SDL_MOUSEBUTTONUP:
                if (ev.button.button == SDL_BUTTON_LEFT) in.mouse_down = 0;
                break;
            default:
                break;
            }
        }

        /* Mouse position, scaled so the window spans in.width x in.height. */
        int mx, my, ww, wh;
        SDL_GetMouseState(&mx, &my);
        SDL_GetWindowSize(window, &ww, &wh);
        in.mouse_x = ww > 0 ? (double)mx * (double)in.width / (double)ww : 0.0;
        in.mouse_y = wh > 0 ? (double)my * (double)in.height / (double)wh : 0.0;
        if (in.mouse_pressed) {
            in.click_x = in.mouse_x;
            in.click_y = in.mouse_y;
        }

        Uint64 now = SDL_GetPerformanceCounter();
        double dt = (double)(now - last) / (double)freq;
        last = now;
        if (dt > 0.1) dt = 0.1; /* don't jump after a stall */

        if (reset) {
            hyd_app_release(state);
            sim_time = 0.0;
            frame_no = 0;
            first = 1;
            in.time = 0.0;
            in.frame = 0;
            state = hyd_app_init(&in);
        }

        if (!paused) {
            if (!first) {
                sim_time += dt;
                frame_no += 1;
            }
            in.dt = first ? 0.0 : dt;
            in.time = sim_time;
            in.frame = frame_no;
            if (!first && hyd_app_has_step) {
                void* next = hyd_app_step(&in, state);
                if (next != state) hyd_app_release(state);
                state = next;
            }
            first = 0;
        } else {
            in.dt = 0.0;
        }

        hyd_app_view(&in, state, &frame);

        if (frame.width != tex_w || frame.height != tex_h || !texture) {
            if (texture) SDL_DestroyTexture(texture);
            texture = SDL_CreateTexture(renderer, SDL_PIXELFORMAT_ARGB8888, SDL_TEXTUREACCESS_STREAMING,
                                        (int)frame.width, (int)frame.height);
            if (!texture) {
                fprintf(stderr, "SDL_CreateTexture: %s\n", SDL_GetError());
                break;
            }
            if (tex_w == 0) SDL_SetWindowSize(window, (int)frame.width * scale, (int)frame.height * scale);
            tex_w = frame.width;
            tex_h = frame.height;
        }
        SDL_UpdateTexture(texture, NULL, frame.pixels, (int)(frame.width * (int64_t)sizeof(uint32_t)));
        SDL_RenderClear(renderer);
        SDL_RenderCopy(renderer, texture, NULL, NULL);
        SDL_RenderPresent(renderer);
        if (save) save_ppm(&frame, saved++);

        fps_frames++;
        if ((double)(now - fps_start) / (double)freq >= 0.5) {
            fps = fps_frames / ((double)(now - fps_start) / (double)freq);
            fps_frames = 0;
            fps_start = now;
            char buf[256];
            snprintf(buf, sizeof buf, "%s  %.1f fps  frame %lld%s", title, fps,
                     (long long)frame_no, paused ? "  [paused]" : "");
            SDL_SetWindowTitle(window, buf);
        }
    }

    hyd_app_release(state);
    free(frame.pixels);
    if (texture) SDL_DestroyTexture(texture);
    SDL_DestroyRenderer(renderer);
    SDL_DestroyWindow(window);
    SDL_Quit();
    return 0;
}
