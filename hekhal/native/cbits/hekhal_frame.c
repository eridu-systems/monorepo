/* Drawing, in pixels. A frame is written down first. Only where it isn't what the last one was is it drawn, which matters where the processor draws.
 * Which places those are is told by tiles, each with a hash of all that is drawn there. */
#include "hekhal_window.h"

typedef struct { int left, top, right, bottom; } Box;

typedef enum {
    /* what has been drawn is under what is drawn from here on */
    LAYER,
    /* what is drawn from here on is to be shown on a drop, and there is none yet */
    WRITE,
    /* it is on the page again */
    PAGE,
    /* what is to be shown on a drop is these pixels, and these letters */
    SOAK,
    FILL,
    LETTER,
    DROP,
    /* a dent or a shadow: those that follow each other are drawn at once */
    PRESS
} Kind;

typedef struct {
    Kind kind;
    /* what it is drawn within, and for ink where its pixels are */
    Box box;
    SDL_FRect from, to;
    Uint8 color[3];
    Body body;
    /* how far around itself a drop shows something, in tiles */
    int reach;
    /* where a drop's parts and a tile's byte for whether it is there are in the frame's data, and ink's letters and pixels */
    size_t numbers, bytes;
    /* those of its tiles that are drawn this time */
    size_t todo;
    int count;
    /* of a letter that rolls: as what, what it is clipped to, and where it begins */
    int rolls;
    Box clip;
    SDL_FRect home;
} Command;

struct Frame {
    /* What is drawn goes to one of two textures, so that drops on one can show what is on the other. What is to be shown on a drop only goes to `written`. All that was drawn last is in `shown`. */
    SDL_Texture *layers[2], *written, *shown;
    int width, height, across, down;
    Uint8 color[3];
    /* what is drawn is within these, on the page and on what is written */
    Box clips[2];
    int is_writing, layer;
    Command *commands;
    int count, room;
    Uint8 *data;
    size_t used, data_room;
    /* where the tiles are of the ink that was soaked last */
    size_t soaked;
    /* of each tile, now, in the last frame, and now but for what rolls */
    Uint64 *hashes, *before, *still;
    /* what is written rolls, and when that was drawn last */
    int is_rolling;
    double rolled;
    /* a byte for each tile */
    Uint8 *changed, *needed, *spread, *some;
    /* nothing of the last frame can stay */
    int is_new;
};

enum { TILE = 32 };

/* A drop that rolls to and fro beside what goes on right now, whose glint is a letter, too. */
enum { NOT, BEAD, GLINT };

/* Hashes. */

static inline Uint64 mixed(Uint64 hash, Uint64 more)
{
    hash = (hash ^ more) * 0x9e3779b97f4a7c15u;
    return hash ^ hash >> 32;
}

/* Of what is a multiple of four bytes. */
static Uint64 hash_of(Uint64 hash, const void *data, size_t size)
{
    const Uint8 *at = data;
    Uint64 word;
    for (; size >= 8; at += 8, size -= 8) SDL_memcpy(&word, at, 8), hash = mixed(hash, word);
    Uint32 half;
    if (size) SDL_memcpy(&half, at, 4), hash = mixed(hash, half);
    return hash;
}

/* Tiles. */

static Box common(Box one, Box other) { return (Box){SDL_max(one.left, other.left), SDL_max(one.top, other.top), SDL_min(one.right, other.right), SDL_min(one.bottom, other.bottom)}; }

static int is_empty(Box box) { return box.left >= box.right || box.top >= box.bottom; }

static Box around(const SDL_FRect *area) { return (Box){SDL_floorf(area->x), SDL_floorf(area->y), SDL_ceilf(area->x + area->w), SDL_ceilf(area->y + area->h)}; }

/* The tiles that a box within the window is in. */
static Box tiles_of(Box box) { return (Box){box.left / TILE, box.top / TILE, (box.right + TILE - 1) / TILE, (box.bottom + TILE - 1) / TILE}; }

/* Which tiles are so near one of these. */
static void grow(const Frame *frame, const Uint8 *these, int reach, Uint8 *grown)
{
    int across = frame->across, down = frame->down;
    for (int row = 0; row < down; row++)
        for (int column = 0, last = -1 - reach, next = 0; column < across; column++) {
            while (next < across && next <= column + reach) {
                if (these[row * across + next]) last = next;
                next++;
            }
            frame->spread[row * across + column] = last >= column - reach;
        }
    for (int column = 0; column < across; column++)
        for (int row = 0, last = -1 - reach, next = 0; row < down; row++) {
            while (next < down && next <= row + reach) {
                if (frame->spread[next * across + column]) last = next;
                next++;
            }
            grown[row * across + column] = last >= row - reach;
        }
}

static int all_are(const Uint8 *tiles, int count)
{
    while (count > 0 && tiles[count - 1]) count--;
    return !count;
}

/* The next rectangle of these tiles, in pixels within a box, which are none of them any longer. */
static int next_area(const Frame *frame, Uint8 *these, Box within, SDL_FRect *area)
{
    int across = frame->across;
    for (int row = 0; row < frame->down; row++)
        for (int column = 0; column < across; column++) {
            if (!these[row * across + column]) continue;
            int right = column, bottom = row;
            while (right < across && these[row * across + right]) right++;
            while (bottom < frame->down && all_are(these + bottom * across + column, right - column)) bottom++;
            for (int line = row; line < bottom; line++) SDL_memset(these + line * across + column, 0, right - column);
            Box box = common(within, (Box){column * TILE, row * TILE, right * TILE, bottom * TILE});
            if (is_empty(box)) continue;
            *area = (SDL_FRect){box.left, box.top, box.right - box.left, box.bottom - box.top};
            return 1;
        }
    return 0;
}

/* Writing down. */

/* Room for so much more of a frame's data, a multiple of eight bytes. */
static size_t room_for(Frame *frame, size_t size)
{
    size_t at = frame->used;
    frame->used += (size + 7) & ~(size_t)7;
    if (frame->used > frame->data_room) frame->data = SDL_realloc(frame->data, frame->data_room = 2 * frame->used);
    return at;
}

static Command *add(Frame *frame, Kind kind)
{
    if (frame->count == frame->room) frame->commands = SDL_realloc(frame->commands, (frame->room = SDL_max(1024, 2 * frame->room)) * sizeof *frame->commands);
    Command *command = &frame->commands[frame->count++];
    *command = (Command){.kind = kind, .box = frame->clips[frame->is_writing]};
    return command;
}

/* Something is drawn on the tiles of a box, or on those of them that are some. */
static void touch(Frame *frame, Box box, const Uint8 *some, Uint64 hash)
{
    if (is_empty(box)) return;
    Box tiles = tiles_of(box);
    hash = mixed(hash, frame->layer << 1 | frame->is_writing);
    for (int row = tiles.top; row < tiles.bottom; row++)
        for (int tile = row * frame->across + tiles.left; tile < row * frame->across + tiles.right; tile++)
            if (!some || some[tile]) frame->hashes[tile] = mixed(frame->hashes[tile], hash);
}

static Box whole(const Frame *frame) { return (Box){0, 0, frame->width, frame->height}; }

static SDL_Texture *layer_of(Window *w, SDL_Texture *old, SDL_BlendMode mode)
{
    if (old) SDL_DestroyTexture(old);
    SDL_Texture *layer = SDL_CreateTexture(w->renderer, SDL_PIXELFORMAT_RGBA32, SDL_TEXTUREACCESS_TARGET, w->frame->width, w->frame->height);
    if (layer) SDL_SetTextureBlendMode(layer, mode);
    return layer;
}

/* Starts a frame. */
int hekhal_window_begin(Window *w, Uint8 red, Uint8 green, Uint8 blue)
{
    int width, height;
    if (!w->frame) w->frame = SDL_calloc(1, sizeof *w->frame);
    Frame *frame = w->frame;
    SDL_SetRenderTarget(w->renderer, NULL);
    SDL_GetRenderOutputSize(w->renderer, &width, &height);
    if (frame->width != width || frame->height != height) {
        frame->width = width, frame->height = height, frame->across = (width + TILE - 1) / TILE, frame->down = (height + TILE - 1) / TILE, frame->is_new = 1;
        int tiles = frame->across * frame->down;
        for (int layer = 0; layer < 2; layer++) frame->layers[layer] = layer_of(w, frame->layers[layer], SDL_BLENDMODE_NONE);
        frame->shown = layer_of(w, frame->shown, SDL_BLENDMODE_NONE), frame->written = layer_of(w, frame->written, SDL_BLENDMODE_BLEND);
        frame->hashes = SDL_realloc(frame->hashes, tiles * sizeof *frame->hashes), frame->before = SDL_realloc(frame->before, tiles * sizeof *frame->before), frame->still = SDL_realloc(frame->still, tiles * sizeof *frame->still);
        for (int map = 0; map < 4; map++) {
            Uint8 **bytes = (Uint8 **[]){&frame->changed, &frame->needed, &frame->spread, &frame->some}[map];
            *bytes = SDL_realloc(*bytes, tiles);
        }
    }
    if (!frame->layers[0] || !frame->layers[1] || !frame->shown || !frame->written) return frame->width = 0;
    frame->color[0] = red, frame->color[1] = green, frame->color[2] = blue;
    frame->count = frame->used = frame->layer = frame->is_writing = frame->is_rolling = 0;
    frame->clips[0] = frame->clips[1] = whole(frame);
    for (int tile = 0; tile < frame->across * frame->down; tile++) frame->hashes[tile] = red << 16 | green << 8 | blue;
    return 1;
}

void hekhal_window_layer(Window *w)
{
    add(w->frame, LAYER);
    w->frame->layer++;
    w->frame->clips[0] = whole(w->frame);
}

/* Shades what is drawn already in a rectangle and a pixel around it, by a number of its own. */
static void press(Window *w, int material, float left, float top, float width, float height, float number, float density, int dark)
{
    Frame *frame = w->frame;
    float numbers[] = {left, top, width, height, number, density, dark, material};
    Command *dent = add(frame, PRESS);
    dent->to = (SDL_FRect){left, top, width, height};
    dent->body = (Body){.size = {frame->width, frame->height}, .cell = number, .density = density, .material = material, .dark = dark};
    dent->box = common(dent->box, around(&(SDL_FRect){left - 1, top - 1, width + 2, height + 2}));
    touch(frame, dent->box, NULL, hash_of(PRESS, numbers, sizeof numbers));
}

/* A dent with the outline of a drop of one part that is so much blurred. */
void hekhal_window_dent(Window *w, float left, float top, float width, float height, float blur, float density, int dark)
{
    press(w, DENT, left, top, width, height, blur, density, dark);
}

/* The shadow of what is over all that is below a rectangle, so strong at that end of it, up to 1. */
void hekhal_window_shadow(Window *w, float left, float top, float width, float height, float strength, float density, int dark)
{
    press(w, SHADOW, left, top, width, height, strength, density, dark);
}

/* What is drawn from here on is written on a drop, or, if not `on`, on the page as before, within what it was clipped to. */
void hekhal_window_write(Window *w, int on)
{
    add(w->frame, on ? WRITE : PAGE);
    w->frame->is_writing = on;
    if (on) w->frame->clips[1] = whole(w->frame);
}

void hekhal_window_clip(Window *w, int x, int y, int width, int height) { w->frame->clips[w->frame->is_writing] = common(whole(w->frame), (Box){x, y, x + width, y + height}); }

void hekhal_window_fill(Window *w, float x, float y, float width, float height, Uint8 red, Uint8 green, Uint8 blue)
{
    Command *fill = add(w->frame, FILL);
    fill->to = (SDL_FRect){x, y, width, height};
    fill->color[0] = red, fill->color[1] = green, fill->color[2] = blue;
    fill->box = common(fill->box, around(&fill->to));
    touch(w->frame, fill->box, NULL, hash_of(red << 16 | green << 8 | blue, &fill->to, sizeof fill->to));
}

/* So many letters, each of seven numbers: where it is in the texture, how wide and high, where it goes, and whether it has colours of its own. */
void hekhal_window_letters(Window *w, const float *letters, int count, Uint8 red, Uint8 green, Uint8 blue)
{
    for (const float *at = letters; at < letters + 7 * count; at += 7) {
        Command *letter = add(w->frame, LETTER);
        Uint32 color = at[6] ? 0xffffff : red << 16 | green << 8 | blue;
        letter->from = (SDL_FRect){at[0], at[1], at[2], at[3]}, letter->to = (SDL_FRect){at[4], at[5], at[2], at[3]};
        letter->color[0] = color >> 16, letter->color[1] = color >> 8, letter->color[2] = color;
        if (w->frame->is_rolling) {
            letter->rolls = BEAD, letter->clip = letter->box, letter->home = letter->to;
            Command glint = *letter;
            glint.rolls = GLINT;
            for (int part = 0; part < 3; part++) glint.color[part] += 0.75f * (w->frame->color[part] - glint.color[part]);
            *add(w->frame, LETTER) = glint;
            continue;
        }
        letter->box = common(letter->box, around(&letter->to));
        touch(w->frame, letter->box, NULL, hash_of(color, at, 6 * sizeof *at));
    }
}

void hekhal_window_keep_letter(Window *w, int x, int y, int width, int height, const unsigned char *pixels)
{
    SDL_Rect area = {x, y, width, height};
    SDL_UpdateTexture(w->letters, &area, pixels, 4 * width);
    for (int row = 0; row < height; row++)
        for (int column = 0; column < width; column++) w->covered[(y + row) * w->letters->w + x + column] = pixels[4 * (row * width + column) + 3];
    /* the texture was emptied, and what was drawn from it can be the same while the letters aren't */
    if (w->frame && !x && !y) w->frame->is_new = 1;
}

const Uint8 *hekhal_window_covered(Window *w) { return w->covered; }

/* Where ink is put before it is drawn, as wide and high as the window. */
Uint8 *hekhal_window_ink(Window *w, int size[2])
{
    int all = w->frame->width * w->frame->height;
    if (w->ink_size != all) {
        SDL_free(w->ink);
        w->ink = SDL_calloc(all, 4), w->ink_size = w->ink ? all : 0;
    }
    size[0] = w->frame->width, size[1] = w->frame->height;
    return w->ink;
}

/* What was put in a box of it is what is written, in a colour, with letters as hekhal_pool_letters has them, and there is none again. The box is made to have the letters, too. */
void hekhal_window_soak(Window *w, int box[4], const float *letters, int count, Uint8 red, Uint8 green, Uint8 blue)
{
    Frame *frame = w->frame;
    int across = frame->across, tiles = across * frame->down, color = red << 16 | green << 8 | blue;
    Box inked = common(whole(frame), (Box){box[0], box[1], box[2], box[3]});
    if (is_empty(inked)) inked = (Box){0, 0, 0, 0};
    size_t some = room_for(frame, tiles), numbers = room_for(frame, 9 * count * sizeof *letters), pitch = 4 * (inked.right - inked.left), bytes = room_for(frame, pitch * (inked.bottom - inked.top));
    SDL_memset(frame->data + some, 0, tiles);
    SDL_memcpy(frame->data + numbers, letters, 9 * count * sizeof *letters);
    frame->is_writing = 1;
    if (!is_empty(inked)) {
        Box there = tiles_of(inked);
        for (int row = there.top; row < there.bottom; row++)
            for (int column = there.left; column < there.right; column++) {
                Box tile = common(inked, (Box){column * TILE, row * TILE, (column + 1) * TILE, (row + 1) * TILE});
                Uint64 hash = 0, any = 0;
                for (int line = tile.top; line < tile.bottom; line++) {
                    const Uint8 *pixels = w->ink + 4 * ((size_t)line * frame->width + tile.left);
                    for (int pixel = 0; pixel < tile.right - tile.left; pixel++) {
                        Uint32 one;
                        SDL_memcpy(&one, pixels + 4 * pixel, 4);
                        if (one) any = 1, hash = mixed(hash, (Uint64)((line - row * TILE) * TILE + tile.left + pixel - column * TILE) << 32 | one);
                    }
                }
                if (!any) continue;
                frame->data[some + row * across + column] = 1;
                touch(frame, tile, NULL, mixed(hash, color));
            }
        for (int line = inked.top; line < inked.bottom; line++) {
            Uint8 *pixels = w->ink + 4 * ((size_t)line * frame->width + inked.left);
            SDL_memcpy(frame->data + bytes + (line - inked.top) * pitch, pixels, pitch);
            SDL_memset(pixels, 0, pitch);
        }
    }
    for (const float *letter = letters; letter < letters + 9 * count; letter += 9) {
        int left = letter[4], top = SDL_min(letter[5], letter[7]), right = (int)letter[6] + 1, bottom = (int)(SDL_max(letter[5], letter[7]) + letter[3]) + 1;
        Box there = common(whole(frame), (Box){left, top, right, bottom});
        box[0] = SDL_min(box[0], left), box[1] = SDL_min(box[1], top), box[2] = SDL_max(box[2], right), box[3] = SDL_max(box[3], bottom);
        touch(frame, there, NULL, hash_of(color, letter, 9 * sizeof *letter));
        if (is_empty(there)) continue;
        there = tiles_of(there);
        for (int row = there.top; row < there.bottom; row++) SDL_memset(frame->data + some + row * across + there.left, 1, there.right - there.left);
    }
    frame->is_writing = 0;
    Command *soak = add(frame, SOAK);
    soak->box = inked, soak->numbers = numbers, soak->count = count, soak->bytes = bytes;
    soak->color[0] = red, soak->color[1] = green, soak->color[2] = blue;
    frame->soaked = some;
}

/* How far around itself a drop shows something of the page, or of what is written, as the shader has it. */
static float reach_of(int material, float density, float height)
{
    float far = SDL_min(4 * density + 1.45f * height, 90 * density);
    switch (material) {
    case INK: return 3.4f * density + 2;
    case WRITTEN: return 5 * density;
    case SHADE: return 11 * density + 1;
    default: return SDL_max(1.25f * height + 1.62f * far + 2 * density, 11 * density) + 1;
    }
}

/* Draws a drop, whose body is where the field of its parts is more than a half, over the layer below. From WRITTEN on, what is written on it is drawn. */
void hekhal_window_drop(Window *w, const float *parts, int count, float density, int material)
{
    Frame *frame = w->frame;
    float from = 1e9f, to = -1e9f, high = 1e9f, low = -1e9f, sharpest = 1e9f, softest = 0, highest = 0;
    for (const float *part = parts; part < parts + PART * count; part += PART) {
        sharpest = SDL_min(sharpest, part[4]), softest = SDL_max(softest, part[4]), highest = SDL_max(highest, part[8]);
        from = SDL_min(from, part[0]), to = SDL_max(to, part[2]);
        high = SDL_min(high, part[1] + SDL_min(part[9], 0)), low = SDL_max(low, part[3] + SDL_max(part[10], 0));
    }
    /* and its shadow */
    float margin = SDL_ceilf(3 * softest + 4 * density);
    from = SDL_max(SDL_floorf(from) - margin, 0), to = SDL_min(SDL_ceilf(to) + margin, frame->width);
    high = SDL_max(SDL_floorf(high) - margin, 0), low = SDL_min(SDL_ceilf(low) + margin, frame->height);
    if (to <= from || low <= high) return;

    /* what is blurred is known from so few cells, and what is large needs none that are smaller than its pixels */
    float cell = SDL_max(sharpest / 2.5f, SDL_max(SDL_min(SDL_clamp(sharpest, 0.4f * density, 0.9f * density), SDL_sqrtf((to - from) * (low - high)) / 200), SDL_max(to - from, low - high) / 1536));
    Command *drop = add(frame, DROP);
    drop->box = common(drop->box, (Box){from, high, to, low});
    if (is_empty(drop->box)) {
        frame->count--;
        return;
    }
    drop->body = (Body){.size = {frame->width, frame->height}, .start = {from, high}, .cell = cell, .density = density, .material = material, .cells = {SDL_ceilf((to - from) / cell), SDL_ceilf((low - high) / cell)}};
    /* above and to the left of the window, and far enough that it comes from much the same side everywhere */
    drop->body.light[0] = frame->width / 2.0f - 1.2f * frame->height, drop->body.light[1] = -2.9f * frame->height, drop->body.light[2] = 1.8f * frame->height;
    drop->reach = SDL_ceilf(reach_of(material, density, highest) / TILE);
    drop->count = count, drop->numbers = room_for(frame, PART * count * sizeof *parts), drop->bytes = room_for(frame, frame->across * frame->down), drop->todo = room_for(frame, frame->across * frame->down);
    SDL_memcpy(frame->data + drop->numbers, parts, PART * count * sizeof *parts);

    Uint8 *there = frame->data + drop->bytes;
    Box tiles = tiles_of(drop->box);
    if (material == INK) grow(frame, frame->data + frame->soaked, drop->reach, frame->some);
    SDL_memset(there, 0, frame->across * frame->down);
    for (int row = tiles.top; row < tiles.bottom; row++)
        for (int column = tiles.left; column < tiles.right; column++) there[row * frame->across + column] = material != INK || frame->some[row * frame->across + column];
    /* where ink is told by what is written alone */
    Uint64 hash = mixed(material, 1000 * density);
    if (material != INK) hash = hash_of(hash_of(hash, &drop->box, sizeof drop->box), parts, PART * count * sizeof *parts);
    touch(frame, drop->box, there, hash);
}

/* Drawing what was written down. */

/* The tiles to draw anew, and before each drop those that it needs, where its own then are those of it to draw. */
static void compare(Frame *frame)
{
    int tiles = frame->across * frame->down;
    for (int tile = 0; tile < tiles; tile++) frame->changed[tile] = frame->is_new || frame->hashes[tile] != frame->before[tile];
    /* a drop shows what has changed around it */
    for (const Command *drop = frame->commands; drop < frame->commands + frame->count; drop++) {
        if (drop->kind != DROP) continue;
        grow(frame, frame->changed, drop->reach, frame->some);
        for (int tile = 0; tile < tiles; tile++) frame->changed[tile] |= frame->some[tile] & frame->data[drop->bytes + tile];
    }
    SDL_memcpy(frame->needed, frame->changed, tiles);
    for (int index = frame->count - 1; index >= 0; index--) {
        const Command *drop = &frame->commands[index];
        if (drop->kind != DROP) continue;
        Uint8 *there = frame->data + drop->todo;
        for (int tile = 0; tile < tiles; tile++) there[tile] = frame->data[drop->bytes + tile] & frame->needed[tile];
        grow(frame, there, drop->reach, frame->some);
        for (int tile = 0; tile < tiles; tile++) frame->needed[tile] |= frame->some[tile];
    }
}

static void color(Window *w, const Uint8 color[3], Uint8 alpha) { SDL_SetRenderDrawColor(w->renderer, color[0], color[1], color[2], alpha); }

/* What is drawn from here on goes there. */
static void onto(Window *w, SDL_Texture *texture, const SDL_FRect *area)
{
    SDL_SetRenderTarget(w->renderer, texture);
    SDL_SetRenderClipRect(w->renderer, &(SDL_Rect){area->x, area->y, area->w, area->h});
}

/* Pixels as they are, which the processor needn't mix for. */
static void copy(Window *w, SDL_Texture *from, const SDL_FRect *area)
{
    SDL_SetTextureScaleMode(from, SDL_SCALEMODE_NEAREST);
    SDL_RenderTexture(w->renderer, from, area, area);
    SDL_SetTextureScaleMode(from, SDL_SCALEMODE_LINEAR);
}

/* What is drawn is cut to a box. That of what isn't cut is all of the area, so that one letter after another is drawn at once. */
static void cut(Window *w, const Box *box, const SDL_FRect *to, const SDL_FRect *area)
{
    Box all = around(to), within = box->left > all.left || box->top > all.top || box->right < all.right || box->bottom < all.bottom ? common(*box, around(area)) : around(area);
    SDL_SetRenderClipRect(w->renderer, &(SDL_Rect){within.left, within.top, within.right - within.left, within.bottom - within.top});
}

static void clear_written(Window *w, const SDL_FRect *area)
{
    SDL_SetTextureColorMod(w->frame->written, 255, 255, 255);
    onto(w, w->frame->written, area);
    color(w, (Uint8[3]){0, 0, 0}, 0);
    SDL_RenderFillRect(w->renderer, area);
}

static void soak(Window *w, const Command *ink, const SDL_FRect *area)
{
    Frame *frame = w->frame;
    clear_written(w, area);
    /* what is put into a texture is there before what was only asked to be drawn on it */
    SDL_FlushRenderer(w->renderer);
    Box box = common(ink->box, around(area));
    int pitch = 4 * (ink->box.right - ink->box.left);
    if (!is_empty(box)) SDL_UpdateTexture(frame->written, &(SDL_Rect){box.left, box.top, box.right - box.left, box.bottom - box.top}, frame->data + ink->bytes + (size_t)(box.top - ink->box.top) * pitch + 4 * (box.left - ink->box.left), pitch);
    onto(w, frame->written, area);
    SDL_SetTextureBlendMode(w->letters, SDL_BLENDMODE_ADD);
    const float *letters = (const float *)(frame->data + ink->numbers);
    for (const float *letter = letters; letter < letters + 9 * ink->count; letter += 9) {
        SDL_FRect from = {letter[0], letter[1], letter[2], letter[3]}, to = {letter[4], letter[5], letter[2], letter[3]};
        SDL_FPoint left = {letter[4], letter[5]}, right = {letter[6], letter[7]}, bottom = {letter[4], letter[5] + letter[3]};
        SDL_SetTextureColorMod(w->letters, 128, 128 * letter[8], 0);
        /* most are where they are to be, and those are quicker drawn */
        if (letter[8] == 0) SDL_RenderTexture(w->renderer, w->letters, &from, &to);
        else SDL_RenderTextureAffine(w->renderer, w->letters, &from, &left, &right, &bottom);
    }
    SDL_SetTextureBlendMode(w->letters, SDL_BLENDMODE_BLEND);
    SDL_SetTextureColorMod(frame->written, ink->color[0], ink->color[1], ink->color[2]);
}

static void draw_drop(Window *w, const Command *drop, SDL_Texture *below)
{
    Frame *frame = w->frame;
    int is_below = drop->body.material < WRITTEN;
    SDL_Texture *under = is_below ? below : frame->written;
    SDL_FRect area;
    SDL_memcpy(frame->some, frame->data + drop->todo, frame->across * frame->down);
    if (!next_area(frame, frame->some, drop->box, &area) || !hekhal_drop_start(w, (const float *)(frame->data + drop->numbers), drop->body.material == INK ? 0 : drop->count, &drop->body)) return;
    SDL_SetTextureBlendMode(under, SDL_BLENDMODE_BLEND);
    do SDL_RenderTexture(w->renderer, under, &area, &area);
    while (next_area(frame, frame->some, drop->box, &area));
    if (is_below) SDL_SetTextureBlendMode(under, SDL_BLENDMODE_NONE);
    hekhal_drop_stop(w);
}

/* Draws the dents or shadows from one on that are alike, the last of which it is. Each goes no further than its box, so that nothing has to be cut. */
static const Command *draw_dents(Window *w, const Command *first, const SDL_FRect *area)
{
    const Command *end = w->frame->commands + w->frame->count, *one = first;
    while (one < end && one->kind == PRESS && one->body.material == first->body.material && one->body.density == first->body.density && one->body.dark == first->body.dark) one++;
    SDL_Vertex *vertices = SDL_malloc(6 * (one - first) * sizeof *vertices), *vertex = vertices;
    for (const Command *dent = first; dent < one; dent++) {
        Box box = common(dent->box, around(area));
        if (is_empty(box)) continue;
        for (int corner = 0; corner < 6; corner++) {
            float x = corner == 1 || corner == 2 || corner == 4 ? box.right : box.left, y = corner == 2 || corner == 4 || corner == 5 ? box.bottom : box.top;
            *vertex++ = (SDL_Vertex){{x, y}, {dent->to.w, dent->to.h, dent->body.cell, 1}, {(x - dent->to.x) / dent->to.w, (y - dent->to.y) / dent->to.h}};
        }
    }
    if (vertex > vertices && hekhal_drop_start(w, NULL, 0, &first->body)) {
        SDL_SetRenderClipRect(w->renderer, &(SDL_Rect){area->x, area->y, area->w, area->h});
        SDL_RenderGeometry(w->renderer, w->letters, vertices, vertex - vertices, NULL, 0);
        hekhal_drop_stop(w);
    }
    SDL_free(vertices);
    return one - 1;
}

/* Draws within an area, to one of the two layers, which it is. */
static SDL_Texture *draw(Window *w, const SDL_FRect *area)
{
    Frame *frame = w->frame;
    SDL_Texture *page = frame->layers[0], *below = frame->layers[1];
    onto(w, page, area);
    color(w, frame->color, 255);
    SDL_RenderFillRect(w->renderer, area);
    for (const Command *one = frame->commands; one < frame->commands + frame->count; one++) {
        switch (one->kind) {
        case LAYER: {
            SDL_Texture *over = below;
            below = page, page = over;
            onto(w, page, area);
            copy(w, below, area);
            break;
        }
        case WRITE: clear_written(w, area); break;
        case PAGE: onto(w, page, area); break;
        case SOAK:
            soak(w, one, area);
            onto(w, page, area);
            break;
        case FILL:
            if (is_empty(common(one->box, around(area)))) break;
            cut(w, &one->box, &one->to, area);
            color(w, one->color, 255);
            SDL_RenderFillRect(w->renderer, &one->to);
            break;
        case LETTER:
            if (is_empty(common(one->box, around(area)))) break;
            cut(w, &one->box, &one->to, area);
            SDL_SetTextureColorMod(w->letters, one->color[0], one->color[1], one->color[2]);
            if (one->rolls) SDL_SetTextureScaleMode(w->letters, SDL_SCALEMODE_LINEAR);
            SDL_RenderTexture(w->renderer, w->letters, &one->from, &one->to);
            if (one->rolls) SDL_SetTextureScaleMode(w->letters, SDL_SCALEMODE_NEAREST);
            break;
        case DROP:
            SDL_SetRenderClipRect(w->renderer, &(SDL_Rect){area->x, area->y, area->w, area->h});
            draw_drop(w, one, below);
            break;
        case PRESS: one = draw_dents(w, one, area); break;
        }
    }
    return page;
}

/* Whether what is written from here on rolls. */
void hekhal_window_rolling(Window *w, int is_rolling) { w->frame->is_rolling = is_rolling; }

static double now(void) { return SDL_GetTicksNS() / 1e9; }

/* Puts what rolls where it is at a time, and is how long it stays there. All of it rolls as one: for a second and a half, and then it rests. */
static double roll(Window *w, double time)
{
    const double period = 3.8, pass = 1.5;
    Frame *frame = w->frame;
    float density = SDL_GetWindowDisplayScale(w->window);
    double at = SDL_fmod(time, period), part = SDL_min(at / pass, 1), way = part * part * (3 - 2 * part), speed = SDL_sin(SDL_PI_D * part), stays = NOBODY;
    if ((int)(time / period) % 2) way = 1 - way;
    for (Command *one = frame->commands; one < frame->commands + frame->count; one++) {
        if (one->kind != LETTER || !one->rolls) continue;
        SDL_FRect home = one->home;
        float wide = home.w * (1 + 0.24 * speed), high = home.h * (1 - 0.13 * speed), left = home.x + 9 * density * way - (wide - home.w) / 2, top = home.y + home.h - high;
        one->to = one->rolls == BEAD ? (SDL_FRect){left, top, wide, high} : (SDL_FRect){left + 0.2f * wide, top + 0.17f * high, 0.3f * wide, 0.26f * high};
        one->box = common(one->clip, around(&one->to));
        if (is_empty(one->box)) continue;
        touch(frame, one->box, NULL, mixed(hash_of(one->color[0] << 16 | one->color[1] << 8 | one->color[2], &one->to, sizeof one->to), hash_of(0, &one->from, sizeof one->from)));
        stays = at < pass ? 0 : period - at;
    }
    return stays;
}

static int show(Window *w);

int hekhal_window_present(Window *w)
{
    SDL_memcpy(w->frame->still, w->frame->hashes, w->frame->across * w->frame->down * sizeof *w->frame->still);
    return show(w);
}

/* In how many milliseconds what rolls is to be drawn again, or -1 if nobody can see any. Twelve pictures a second are enough, and cost next to nothing. */
int hekhal_window_rolls(Window *w)
{
    if (!w->frame || !w->frame->width || w->stays == NOBODY || SDL_GetWindowFlags(w->window) & (SDL_WINDOW_HIDDEN | SDL_WINDOW_MINIMIZED | SDL_WINDOW_OCCLUDED)) return -1;
    return SDL_max(0, 1000 * (w->frame->rolled + SDL_max(1.0 / 12, w->stays) - now()));
}

/* Draws the last frame again, with what rolls where it is by now. */
void hekhal_window_roll(Window *w)
{
    SDL_memcpy(w->frame->hashes, w->frame->still, w->frame->across * w->frame->down * sizeof *w->frame->still);
    hekhal_times_rest();
    show(w);
}

static int show(Window *w)
{
    Frame *frame = w->frame;
    frame->rolled = now(), w->stays = roll(w, frame->rolled);
    Box window = whole(frame), area = {frame->width, frame->height, 0, 0};
    SDL_FRect part;
    compare(frame);
    while (next_area(frame, frame->needed, window, &part)) area = (Box){SDL_min(area.left, part.x), SDL_min(area.top, part.y), SDL_max(area.right, part.x + part.w), SDL_max(area.bottom, part.y + part.h)};
    if (!is_empty(area)) {
        w->parts_used = 0;
        SDL_SetRenderDrawBlendMode(w->renderer, SDL_BLENDMODE_NONE);
        SDL_Texture *page = draw(w, &(SDL_FRect){area.left, area.top, area.right - area.left, area.bottom - area.top});
        onto(w, frame->shown, &(SDL_FRect){0, 0, frame->width, frame->height});
        while (next_area(frame, frame->changed, window, &part)) copy(w, page, &part);
    }
    Uint64 *hashes = frame->hashes;
    frame->hashes = frame->before, frame->before = hashes, frame->is_new = 0;
    SDL_SetRenderTarget(w->renderer, NULL);
    copy(w, frame->shown, NULL);
    Uint64 drawn = SDL_GetTicksNS();
    int is_shown = SDL_RenderPresent(w->renderer);
    hekhal_times_shown(drawn);
    return is_shown;
}
