/* hyd_app_headless.c - run an interactive Hydrangea app without a display.
 *
 * Renders a fixed number of frames at a fixed 60 Hz clock and writes each one
 * as a binary PPM.  Useful for tests, for rendering an animation offline, and
 * on machines without SDL.
 *
 * Usage: app [--frames=N] [--out=DIR] [--size=WxH] [--mouse=X,Y] [--every=K]
 *   --frames  number of frames to run (default 1)
 *   --out     directory for frame_NNNN.ppm (default .)
 *   --size    requested framebuffer size, passed to the program as
 *             width/height (default 640x480)
 *   --mouse   hold the left button down at X,Y (framebuffer pixels) for the
 *             whole run; the press happens on frame 0
 *   --every   write only every K-th frame, plus the last (default 1)
 */
#include "hyd_app.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static int write_ppm(const char* path, const hyd_app_frame_t* f) {
    FILE* fp = fopen(path, "wb");
    if (!fp) {
        perror(path);
        return 0;
    }
    fprintf(fp, "P6\n%lld %lld\n255\n", (long long)f->width, (long long)f->height);
    size_t n = (size_t)(f->width * f->height);
    unsigned char* row = (unsigned char*)malloc(n * 3);
    for (size_t i = 0; i < n; i++) {
        uint32_t p = f->pixels[i];
        row[3 * i + 0] = (unsigned char)((p >> 16) & 0xFF);
        row[3 * i + 1] = (unsigned char)((p >> 8) & 0xFF);
        row[3 * i + 2] = (unsigned char)(p & 0xFF);
    }
    fwrite(row, 1, n * 3, fp);
    free(row);
    fclose(fp);
    return 1;
}

static const char* arg_value(const char* arg, const char* name) {
    size_t len = strlen(name);
    return strncmp(arg, name, len) == 0 ? arg + len : NULL;
}

int main(int argc, char** argv) {
    long frames = 1, every = 1, written = 0;
    const char* out_dir = ".";
    long width = 640, height = 480;
    int mouse = 0;
    double mx = 0.0, my = 0.0;

    for (int i = 1; i < argc; i++) {
        const char* v;
        if ((v = arg_value(argv[i], "--frames="))) frames = atol(v);
        else if ((v = arg_value(argv[i], "--out="))) out_dir = v;
        else if ((v = arg_value(argv[i], "--every="))) every = atol(v) > 0 ? atol(v) : 1;
        else if ((v = arg_value(argv[i], "--size="))) {
            if (sscanf(v, "%ldx%ld", &width, &height) != 2) {
                fprintf(stderr, "bad --size, expected WxH: %s\n", v);
                return 2;
            }
        } else if ((v = arg_value(argv[i], "--mouse="))) {
            if (sscanf(v, "%lf,%lf", &mx, &my) != 2) {
                fprintf(stderr, "bad --mouse, expected X,Y: %s\n", v);
                return 2;
            }
            mouse = 1;
        } else {
            fprintf(stderr, "unknown argument: %s\n", argv[i]);
            return 2;
        }
    }

    hyd_app_input_t in;
    memset(&in, 0, sizeof in);
    in.dt = 1.0 / 60.0;
    in.width = width;
    in.height = height;
    in.mouse_x = mx;
    in.mouse_y = my;
    in.click_x = mx;
    in.click_y = my;

    hyd_app_frame_t frame;
    memset(&frame, 0, sizeof frame);

    void* state = hyd_app_init(&in);
    char path[4096];
    for (long f = 0; f < frames; f++) {
        in.frame = f;
        in.time = (double)f / 60.0;
        in.mouse_down = mouse;
        in.mouse_pressed = mouse && f == 0;
        if (f > 0 && hyd_app_has_step) {
            void* next = hyd_app_step(&in, state);
            if (next != state) hyd_app_release(state);
            state = next;
        }
        hyd_app_view(&in, state, &frame);
        if (f % every == 0 || f == frames - 1) {
            snprintf(path, sizeof path, "%s/frame_%04ld.ppm", out_dir, f);
            if (!write_ppm(path, &frame)) return 1;
            written++;
        }
    }
    hyd_app_release(state);
    free(frame.pixels);
    printf("ran %ld frame(s), wrote %ld of %lldx%lld to %s\n", frames, written,
           (long long)frame.width, (long long)frame.height, out_dir);
    return 0;
}
