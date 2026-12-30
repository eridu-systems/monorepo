/* Fonts and shaping by HarfBuzz, for Hekhal.Internal.Shape. A font is measured at 65536 units to its em. */
#include <hb-ot.h>
#include <hb.h>

hb_font_t *hekhal_font_open(const char *file)
{
    hb_blob_t *blob = hb_blob_create_from_file_or_fail(file);
    if (!blob) return NULL;
    hb_face_t *face = hb_face_create(blob, 0);
    hb_blob_destroy(blob);
    if (hb_face_get_glyph_count(face) == 0) {
        hb_face_destroy(face);
        return NULL;
    }
    hb_font_t *font = hb_font_create(face);
    hb_face_destroy(face);
    hb_font_set_scale(font, 65536, 65536);
    hb_font_make_immutable(font);
    return font;
}

void hekhal_font_close(hb_font_t *font) { hb_font_destroy(font); }

int hekhal_font_ascent(hb_font_t *font)
{
    hb_font_extents_t extents;
    hb_font_get_h_extents(font, &extents);
    return extents.ascender;
}

int hekhal_font_descent(hb_font_t *font)
{
    hb_font_extents_t extents;
    hb_font_get_h_extents(font, &extents);
    return -extents.descender;
}

/* how high a character is, or half an em if the font lacks it */
int hekhal_font_height(hb_font_t *font, hb_codepoint_t character)
{
    hb_codepoint_t glyph;
    hb_glyph_extents_t extents;
    if (!hb_font_get_nominal_glyph(font, character, &glyph) || !hb_font_get_glyph_extents(font, glyph, &extents)) return 32768;
    return extents.y_bearing;
}

/* how much of a glyph's advance is before its ink and after it: nothing if it has no ink */
void hekhal_glyph_bearings(hb_font_t *font, hb_codepoint_t glyph, int *before, int *after)
{
    hb_glyph_extents_t extents;
    *before = *after = 0;
    if (!hb_font_get_glyph_extents(font, glyph, &extents) || extents.width == 0) return;
    *before = extents.x_bearing;
    *after = hb_font_get_glyph_h_advance(font, glyph) - extents.x_bearing - extents.width;
}

/* the shaped text, which the caller destroys */
hb_buffer_t *hekhal_shape(hb_font_t *font, const char *text, int size)
{
    hb_buffer_t *buffer = hb_buffer_create();
    hb_buffer_add_utf8(buffer, text, size, 0, size);
    hb_buffer_guess_segment_properties(buffer);
    hb_shape(font, buffer, NULL, 0);
    return buffer;
}
