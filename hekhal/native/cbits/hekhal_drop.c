/* Drops, which the shader draws: the GPU adds up a drop's parts, and draws their sum. */
#include "hekhal_window.h"

/* The state in which the shader reads a texture besides the one that is drawn. */
static SDL_GPURenderState *reading(Window *w, SDL_Texture *texture)
{
    SDL_GPUTextureSamplerBinding binding = {.texture = SDL_GetPointerProperty(SDL_GetTextureProperties(texture), SDL_PROP_TEXTURE_GPU_TEXTURE_POINTER, NULL), .sampler = w->sampler};
    return SDL_CreateGPURenderState(w->renderer, &(SDL_GPURenderStateCreateInfo){.fragment_shader = w->fragment, .num_sampler_bindings = 1, .sampler_bindings = &binding});
}

/* Has the GPU add up a drop's parts, in cells from a place on. */
static int sum_up(Window *w, const float *parts, int count, const Body *body)
{
    int high = (count + PARTS_ACROSS - 1) / PARTS_ACROSS, columns = body->cells[0], rows = body->cells[1];
    if (!w->parts || w->parts->h < w->parts_used + high) {
        int height = SDL_max(256, 2 * (w->parts_used + high));
        if (w->summing) SDL_DestroyGPURenderState(w->summing);
        if (w->parts) SDL_DestroyTexture(w->parts);
        w->parts_used = 0;
        if (!(w->parts = SDL_CreateTexture(w->renderer, SDL_PIXELFORMAT_RGBA32, SDL_TEXTUREACCESS_STATIC, PART * PARTS_ACROSS, height))) return 0;
        SDL_SetTextureBlendMode(w->parts, SDL_ComposeCustomBlendMode(SDL_BLENDFACTOR_ONE, SDL_BLENDFACTOR_ONE, SDL_BLENDOPERATION_ADD, SDL_BLENDFACTOR_ONE, SDL_BLENDFACTOR_ONE, SDL_BLENDOPERATION_ADD));
        if (!(w->summing = reading(w, w->parts))) return 0;
    }
    if (!w->field || w->field->w < columns || w->field->h < rows) {
        int width = SDL_max(columns, w->field ? w->field->w : 0), height = SDL_max(rows, w->field ? w->field->h : 0);
        if (w->drawing) SDL_DestroyGPURenderState(w->drawing);
        if (w->field) SDL_DestroyTexture(w->field);
        SDL_PropertiesID how = SDL_CreateProperties();
        SDL_SetNumberProperty(how, SDL_PROP_TEXTURE_CREATE_FORMAT_NUMBER, SDL_PIXELFORMAT_RGBA64_FLOAT);
        SDL_SetNumberProperty(how, SDL_PROP_TEXTURE_CREATE_ACCESS_NUMBER, SDL_TEXTUREACCESS_TARGET);
        SDL_SetNumberProperty(how, SDL_PROP_TEXTURE_CREATE_WIDTH_NUMBER, (width + 63) & ~63);
        SDL_SetNumberProperty(how, SDL_PROP_TEXTURE_CREATE_HEIGHT_NUMBER, (height + 63) & ~63);
        /* its numbers are no colours, which would be converted */
        SDL_SetNumberProperty(how, SDL_PROP_TEXTURE_CREATE_COLORSPACE_NUMBER, SDL_COLORSPACE_SRGB);
        w->field = SDL_CreateTextureWithProperties(w->renderer, how);
        SDL_DestroyProperties(how);
        if (!w->field || !(w->drawing = reading(w, w->field))) return 0;
    }

    int whole = count / PARTS_ACROSS, left = count % PARTS_ACROSS, first = w->parts_used * PARTS_ACROSS;
    if (whole) SDL_UpdateTexture(w->parts, &(SDL_Rect){0, w->parts_used, PART * PARTS_ACROSS, whole}, parts, PART * PARTS_ACROSS * sizeof *parts);
    if (left) SDL_UpdateTexture(w->parts, &(SDL_Rect){0, w->parts_used + whole, PART * left, 1}, parts + PART * PARTS_ACROSS * whole, PART * left * sizeof *parts);
    w->parts_used += high;

    SDL_Vertex *vertices = SDL_malloc(6 * count * sizeof *vertices), *vertex = vertices;
    for (int index = 0; index < count; index++) {
        const float *part = parts + PART * index;
        if (part[2] <= part[0] || part[3] <= part[1]) continue;
        float reach = 3.2f * part[4], cell = body->cell;
        float x[2] = {(part[0] - reach - body->start[0]) / cell, (part[2] + reach - body->start[0]) / cell}, y[2] = {(part[1] + SDL_min(part[9], 0) - reach - body->start[1]) / cell, (part[3] + SDL_max(part[10], 0) + reach - body->start[1]) / cell};
        for (int corner = 0; corner < 6; corner++) *vertex++ = (SDL_Vertex){{x[corner == 1 || corner == 2 || corner == 4], y[corner == 2 || corner == 4 || corner == 5]}, {first + index, 0, 0, 0}, {0, 0}};
    }
    SDL_Texture *target = SDL_GetRenderTarget(w->renderer);
    SDL_SetRenderTarget(w->renderer, w->field);
    SDL_SetRenderDrawColor(w->renderer, 0, 0, 0, 0);
    SDL_RenderClear(w->renderer);
    Body summed = *body;
    summed.material = FIELD;
    SDL_SetGPURenderStateFragmentUniforms(w->summing, 0, &summed, sizeof summed);
    SDL_SetGPURenderState(w->renderer, w->summing);
    SDL_RenderGeometry(w->renderer, w->parts, vertices, vertex - vertices, NULL, 0);
    SDL_SetGPURenderState(w->renderer, NULL);
    SDL_SetRenderTarget(w->renderer, target);
    SDL_free(vertices);
    return 1;
}

int hekhal_drop_start(Window *w, const float *parts, int count, const Body *body)
{
    static const float none[PART];
    if (count ? !sum_up(w, parts, count, body) : !w->drawing && !sum_up(w, none, 1, &(Body){.cell = 1, .cells = {1, 1}})) return 0;
    SDL_SetGPURenderStateFragmentUniforms(w->drawing, 0, body, sizeof *body);
    return SDL_SetGPURenderState(w->renderer, w->drawing);
}

void hekhal_drop_stop(Window *w) { SDL_SetGPURenderState(w->renderer, NULL); }
