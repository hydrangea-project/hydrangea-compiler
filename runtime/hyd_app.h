/* hyd_app.h - the interface between an interactive Hydrangea app and its host.
 *
 * The compiler (--app) generates the hyd_app_* functions below from a program
 * that defines `view` (and optionally `init` and `step`).  A host owns the
 * event loop: it fills a hyd_app_input_t each frame, threads the opaque
 * state through hyd_app_step, and shows the frames hyd_app_view renders.
 * Two hosts ship with the runtime: hyd_app_sdl.c (a window) and
 * hyd_app_headless.c (PPM files, no display needed).
 *
 * A host needs nothing else from the runtime: it never touches Hydrangea
 * arrays, only the pixel buffer in hyd_app_frame_t.
 */
#ifndef HYD_APP_H
#define HYD_APP_H

#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

/* Per-frame inputs, seen by the program as the record `input`.  Mouse
 * positions run from (0, 0) at the top left to (width, height) at the bottom
 * right, with y pointing down, even if the frames shown have another size. */
typedef struct {
    double  time;          /* seconds since start, frozen while paused */
    double  dt;            /* seconds since the previous frame */
    int64_t frame;         /* frames since start */
    int64_t width;         /* requested framebuffer width */
    int64_t height;        /* requested framebuffer height */
    double  mouse_x;
    double  mouse_y;
    int64_t mouse_down;    /* left button held */
    int64_t mouse_pressed; /* left button went down this frame */
    double  click_x;       /* position of the last press */
    double  click_y;
} hyd_app_input_t;

/* A rendered frame: width * height packed 0xAARRGGBB pixels, row 0 at the
 * top.  The host owns the buffer; hyd_app_view grows it as needed.  Start
 * with all fields zero and free(pixels) when done. */
typedef struct {
    uint32_t* pixels;
    int64_t   width;
    int64_t   height;
    size_t    capacity;
} hyd_app_frame_t;

/* 1 when the program defines `init` (and so has state between frames). */
extern const int hyd_app_stateful;
/* 1 when it also defines `step`. */
extern const int hyd_app_has_step;

/* The initial state (NULL for a stateless app). */
void* hyd_app_init(const hyd_app_input_t* in);
/* The next state.  The old state is not consumed: release it afterwards.
 * Without `step` this returns `state` itself, so release only if the
 * result differs. */
void* hyd_app_step(const hyd_app_input_t* in, void* state);
/* Render the current state into `out`. */
void  hyd_app_view(const hyd_app_input_t* in, void* state, hyd_app_frame_t* out);
/* Free a state hyd_app_init or hyd_app_step returned (NULL is ignored). */
void  hyd_app_release(void* state);

#ifdef __cplusplus
}
#endif

#endif /* HYD_APP_H */
