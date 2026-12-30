/* What the files of a window share. */
#include <SDL3/SDL.h>

/* What a frame draws, in the order that it does, and what the last one drew: hekhal_frame.c. */
typedef struct Frame Frame;

typedef struct {
    SDL_Window *window;
    SDL_Renderer *renderer;
    SDL_Texture *letters;
    /* the parts of all drops of a frame, and the field of the one that is drawn, each with the state that has the shader read it */
    SDL_Texture *parts, *field;
    SDL_GPURenderState *summing, *drawing;
    int parts_used;
    SDL_GPUShader *fragment;
    SDL_GPUSampler *sampler;
    /* how much of each of the letters' pixels is covered, and ink that is to be drawn, for each of the window's, which is none but while it is put there */
    Uint8 *covered, *ink;
    int ink_size;
    Frame *frame;
    /* for how many seconds what rolls stays as it was drawn, or NOBODY if nothing does */
    double stays;
    Uint32 woken;
    double pressed[2]; /* where the mouse's button last went down */
} Window;

/* As the shader has it. */
typedef struct {
    float light[4];
    float size[2], start[2];
    float cell, density;
    Sint32 material;
    float dark;
    Sint32 cells[2], unused[2];
} Body;

/* As Hekhal.Native.Window has them, but for the last. */
enum { MERCURY, PEWTER, GLASS, SHADE, WRITTEN, INK, DENT, SHADOW, FIELD };

/* A part is a rectangle blurred by a Gaussian of a deviation, and its body, another rectangle: left, top, right, bottom, blur, left, top, width, height,
 * and how much further down its top and its bottom are at its right than at its left.
 * Each number is a texel, as its four bytes, and so many parts are next to each other. */
enum { PART = 11, PARTS_ACROSS = 128 };

/* Has the shader draw a drop's body wherever the next textures are drawn, until told to stop. Ink, dents and shadows have no parts. */
int hekhal_drop_start(Window *w, const float *parts, int count, const Body *body);
void hekhal_drop_stop(Window *w);

enum { NOBODY = -1 };
int hekhal_window_rolls(Window *w);
void hekhal_window_roll(Window *w);

/* A frame is shown that was drawn by a time, in motion unless there was a rest before it. */
void hekhal_times_shown(Uint64 drawn);
void hekhal_times_rest(void);
