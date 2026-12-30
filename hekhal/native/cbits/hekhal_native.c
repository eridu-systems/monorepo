/* For Hekhal.Native's modules: SDL's window and events, letters drawn by FreeType into
 * one texture. No struct is laid out in Haskell: an event is numbers and a text. */
#include "hekhal_window.h"
#include <ft2build.h>
#include FT_FREETYPE_H
#include FT_OUTLINE_H

/* `shader` draws drops. */
Window *hekhal_window_open(const char *title, int width, int height, int letters_size, const Uint8 *shader, int shader_size)
{
    SDL_SetAppMetadata(title, NULL, "systems.eridu.hekhal");
    if (!SDL_Init(SDL_INIT_VIDEO)) return NULL;
    Window *w = SDL_calloc(1, sizeof *w);
    w->woken = SDL_RegisterEvents(1);
    w->window = SDL_CreateWindow(title, width, height, SDL_WINDOW_RESIZABLE | SDL_WINDOW_HIGH_PIXEL_DENSITY);
    if (!w->window) return NULL;
    w->renderer = SDL_CreateGPURenderer(NULL, w->window);
    if (!w->renderer) return NULL;
    SDL_SetRenderVSync(w->renderer, 1);
    /* it draws its own */
    SDL_HideCursor();
    w->letters = SDL_CreateTexture(w->renderer, SDL_PIXELFORMAT_RGBA32, SDL_TEXTUREACCESS_STATIC, letters_size, letters_size);
    w->covered = SDL_calloc(letters_size, letters_size);
    if (!w->letters || !w->covered) return NULL;
    SDL_SetTextureScaleMode(w->letters, SDL_SCALEMODE_NEAREST);
    SDL_SetTextureBlendMode(w->letters, SDL_BLENDMODE_BLEND);

    SDL_GPUDevice *device = SDL_GetGPURendererDevice(w->renderer);
    w->fragment = SDL_CreateGPUShader(device, &(SDL_GPUShaderCreateInfo){.code = shader, .code_size = shader_size, .entrypoint = "main", .format = SDL_GPU_SHADERFORMAT_SPIRV, .stage = SDL_GPU_SHADERSTAGE_FRAGMENT, .num_samplers = 2, .num_uniform_buffers = 1});
    w->sampler = SDL_CreateGPUSampler(device, &(SDL_GPUSamplerCreateInfo){0});
    return w->fragment && w->sampler ? w : NULL;
}

const char *hekhal_window_error(void) { return SDL_GetError(); }

/* the only one of these that other threads may call */
void hekhal_window_wake(Window *w)
{
    SDL_Event event = {0};
    event.type = w->woken;
    SDL_PushEvent(&event);
}

/* How many pixels a unit of a scene is. A phone's SDL counts its window in pixels, and says apart how large things are to be. */
double hekhal_window_density(Window *w) { return SDL_GetWindowDisplayScale(w->window); }

/* How many of SDL's units a unit of a scene is. */
static float unit(Window *w) { return SDL_GetWindowDisplayScale(w->window) / SDL_GetWindowPixelDensity(w->window); }

void hekhal_window_size(Window *w, int *width, int *height)
{
    SDL_GetWindowSize(w->window, width, height);
    *width /= unit(w), *height /= unit(w);
}

void hekhal_window_title(Window *w, const char *title) { SDL_SetWindowTitle(w->window, title); }

void hekhal_window_typing(Window *w, int typing)
{
    if (typing) SDL_StartTextInput(w->window);
    else SDL_StopTextInput(w->window);
}

/* where an input method puts its candidates */
void hekhal_window_typing_at(Window *w, int x, int y, int width, int height)
{
    float by = unit(w);
    SDL_Rect area = {x * by, y * by, width * by, height * by};
    SDL_SetTextInputArea(w->window, &area, 0);
}

/* Whether the desktop is dark, as far as it says. */
int hekhal_window_dark(void) { return SDL_GetSystemTheme() == SDL_SYSTEM_THEME_DARK; }

enum { OTHER, WOKEN, KEY, TEXT, COMPOSING, WHEEL, SIZE, FOCUS, CLOSE, POINTER, AWAY, CLICK, DRAG, THEME, TAP };

/* Waits for an event if told to, and gives its kind, or -1 if there is none. A key is its phase (0 pressed, 1 repeated, 2 released),
 * its SDL keycode with shift applied, and its modifiers. */
int hekhal_window_next(Window *w, int wait, double *numbers, char *text, int capacity)
{
    SDL_Event event;
    if (wait) hekhal_times_rest();
    if (wait) {
        int still;
        while ((still = hekhal_window_rolls(w)) >= 0 && !SDL_WaitEventTimeout(&event, still)) hekhal_window_roll(w);
        if (still < 0 && !SDL_WaitEvent(&event)) return -1;
    } else if (!SDL_PollEvent(&event)) return -1;
    if (event.type == w->woken) return WOKEN;
    switch (event.type) {
    case SDL_EVENT_KEY_DOWN:
    case SDL_EVENT_KEY_UP:
        numbers[0] = event.type == SDL_EVENT_KEY_UP ? 2 : event.key.repeat ? 1 : 0;
        numbers[1] = SDL_GetKeyFromScancode(event.key.scancode, event.key.mod & ~(SDL_KMOD_CTRL | SDL_KMOD_ALT | SDL_KMOD_GUI), false);
        numbers[2] = (event.key.mod & SDL_KMOD_SHIFT ? 1 : 0) | (event.key.mod & SDL_KMOD_CTRL ? 2 : 0) | (event.key.mod & SDL_KMOD_ALT ? 4 : 0) | (event.key.mod & SDL_KMOD_GUI ? 8 : 0);
        return KEY;
    case SDL_EVENT_TEXT_INPUT: SDL_strlcpy(text, event.text.text, capacity); return TEXT;
    case SDL_EVENT_TEXT_EDITING: SDL_strlcpy(text, event.edit.text, capacity); return COMPOSING;
    case SDL_EVENT_MOUSE_MOTION:
        numbers[0] = event.motion.x / unit(w);
        numbers[1] = event.motion.y / unit(w);
        return event.motion.state & SDL_BUTTON_LMASK ? DRAG : POINTER;
    case SDL_EVENT_MOUSE_BUTTON_DOWN:
        if (event.button.button != SDL_BUTTON_LEFT) return OTHER;
        numbers[0] = event.button.x / unit(w);
        numbers[1] = event.button.y / unit(w);
        w->pressed[0] = numbers[0], w->pressed[1] = numbers[1];
        return CLICK;
    case SDL_EVENT_MOUSE_BUTTON_UP:
        numbers[0] = event.button.x / unit(w);
        numbers[1] = event.button.y / unit(w);
        return event.button.button == SDL_BUTTON_LEFT && SDL_fabs(numbers[0] - w->pressed[0]) + SDL_fabs(numbers[1] - w->pressed[1]) < 4 ? TAP : POINTER;
    case SDL_EVENT_WINDOW_MOUSE_LEAVE: return AWAY;
    case SDL_EVENT_MOUSE_WHEEL:
        numbers[0] = event.wheel.mouse_x / unit(w);
        numbers[1] = event.wheel.mouse_y / unit(w);
        numbers[2] = event.wheel.direction == SDL_MOUSEWHEEL_FLIPPED ? event.wheel.y : -event.wheel.y;
        return WHEEL;
    case SDL_EVENT_WINDOW_RESIZED:
    case SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED:
    case SDL_EVENT_WINDOW_EXPOSED: return SIZE;
    case SDL_EVENT_WINDOW_FOCUS_GAINED: numbers[0] = 1; return FOCUS;
    case SDL_EVENT_WINDOW_FOCUS_LOST: numbers[0] = 0; return FOCUS;
    case SDL_EVENT_SYSTEM_THEME_CHANGED: numbers[0] = hekhal_window_dark(); return THEME;
    case SDL_EVENT_WINDOW_CLOSE_REQUESTED:
    case SDL_EVENT_QUIT: return CLOSE;
    default: return OTHER;
    }
}

void hekhal_window_copy(const char *text) { SDL_SetClipboardText(text); }

int hekhal_window_browse(const char *address) { return SDL_OpenURL(address); }

/* What is on the clipboard, for the caller to free. */
char *hekhal_window_clipboard(void) { return SDL_GetClipboardText(); }

/* What draws the window: the device and its driver, for people. */
void hekhal_window_driver(Window *w, char *text, int capacity)
{
    SDL_PropertiesID device = SDL_GetGPUDeviceProperties(SDL_GetGPURendererDevice(w->renderer));
    SDL_snprintf(text, capacity, "%s (%s %s)", SDL_GetStringProperty(device, SDL_PROP_GPU_DEVICE_NAME_STRING, "unknown"), SDL_GetStringProperty(device, SDL_PROP_GPU_DEVICE_DRIVER_NAME_STRING, "unknown"), SDL_GetStringProperty(device, SDL_PROP_GPU_DEVICE_DRIVER_INFO_STRING, ""));
}

/* Letters. */

FT_Face hekhal_letters_open(const char *file)
{
    static FT_Library library;
    FT_Face face;
    if (!library && FT_Init_FreeType(&library)) return NULL;
    return FT_New_Face(library, file, 0, &face) ? NULL : face;
}

/* A letter of a size in pixels, `along` a part of a pixel to the right, as white with its coverage for its opacity, or in its own
 * colours, in pixels that the caller frees with hekhal_letter_free. The box is its left and top from the pen, up positive, its width and
 * height, and whether the colours are its own. */
unsigned char *hekhal_letter(FT_Face face, unsigned index, double size, double along, int box[5])
{
    int fixed = FT_IS_SCALABLE(face) ? 0 : 1;
    if (fixed) FT_Select_Size(face, face->num_fixed_sizes - 1);
    else FT_Set_Char_Size(face, 0, (FT_F26Dot6)(size * 64 + 0.5), 72, 72);
    if (FT_Load_Glyph(face, index, FT_LOAD_NO_HINTING | FT_LOAD_COLOR)) return NULL;
    if (face->glyph->format == FT_GLYPH_FORMAT_OUTLINE) FT_Outline_Translate(&face->glyph->outline, (FT_Pos)(along * 64), 0);
    if (FT_Render_Glyph(face->glyph, FT_RENDER_MODE_NORMAL)) return NULL;
    FT_Bitmap *bitmap = &face->glyph->bitmap;
    double shrink = fixed ? size / face->size->metrics.y_ppem : 1;
    int width = SDL_ceil(bitmap->width * shrink), height = SDL_ceil(bitmap->rows * shrink);
    box[0] = SDL_floor(face->glyph->bitmap_left * shrink);
    box[1] = SDL_ceil(face->glyph->bitmap_top * shrink);
    box[2] = width;
    box[3] = height;
    box[4] = bitmap->pixel_mode == FT_PIXEL_MODE_BGRA;
    if (!width || !height) return NULL;
    SDL_Surface *whole = SDL_CreateSurface(bitmap->width, bitmap->rows, SDL_PIXELFORMAT_RGBA32);
    for (unsigned row = 0; row < bitmap->rows; row++)
        for (unsigned column = 0; column < bitmap->width; column++) {
            Uint8 *to = (Uint8 *)whole->pixels + row * whole->pitch + 4 * column;
            const Uint8 *from = bitmap->buffer + (int)row * bitmap->pitch;
            if (box[4]) {
                /* FreeType's colours are premultiplied, SDL's aren't */
                from += 4 * column;
                Uint8 alpha = from[3];
                for (int channel = 0; channel < 3; channel++) to[channel] = alpha ? from[2 - channel] * 255 / alpha : 0;
                to[3] = alpha;
            } else {
                to[0] = to[1] = to[2] = 255;
                to[3] = bitmap->pixel_mode == FT_PIXEL_MODE_MONO ? (from[column / 8] >> (7 - column % 8) & 1) * 255 : from[column];
            }
        }
    SDL_Surface *sized = fixed ? SDL_ScaleSurface(whole, width, height, SDL_SCALEMODE_LINEAR) : whole;
    unsigned char *pixels = SDL_malloc(4 * width * height);
    for (int row = 0; row < height; row++) SDL_memcpy(pixels + 4 * width * row, (Uint8 *)sized->pixels + row * sized->pitch, 4 * width);
    if (sized != whole) SDL_DestroySurface(sized);
    SDL_DestroySurface(whole);
    return pixels;
}

void hekhal_letter_free(unsigned char *pixels) { SDL_free(pixels); }
