/* A flat view of libvterm for hekhal's Haskell: one handle that keeps the screen,
 * the scrollback and what the emulator says back, and calls that read them as arrays
 * of integers, so that no callback crosses into Haskell and no struct is laid out there. */
#include <malloc.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <vterm.h>

#define SCROLLBACK_LINES 10000
#define INTS_PER_CELL 10

typedef struct {
    int cols;
    VTermScreenCell *cells;
} Line;

typedef struct {
    VTerm *vt;
    VTermScreen *screen;
    int alternate, cursor_visible, cursor_shape, cursor_blink, mouse;
    char *out;
    size_t out_length, out_capacity;
    Line *lines;
    int first, count;
} Term;

static void keep_output(const char *bytes, size_t length, void *user)
{
    Term *t = user;
    if (t->out_length + length > t->out_capacity) {
        t->out_capacity = (t->out_length + length) * 2;
        t->out = realloc(t->out, t->out_capacity);
    }
    memcpy(t->out + t->out_length, bytes, length);
    t->out_length += length;
}

static int set_property(VTermProp property, VTermValue *value, void *user)
{
    Term *t = user;
    switch (property) {
    case VTERM_PROP_ALTSCREEN: t->alternate = value->boolean; break;
    case VTERM_PROP_CURSORVISIBLE: t->cursor_visible = value->boolean; break;
    case VTERM_PROP_CURSORSHAPE: t->cursor_shape = value->number; break;
    case VTERM_PROP_CURSORBLINK: t->cursor_blink = value->boolean; break;
    case VTERM_PROP_MOUSE: t->mouse = value->number; break;
    default: break;
    }
    return 1;
}

static void drop_line(Line *line)
{
    free(line->cells);
    line->cells = NULL;
}

static int push_line(int cols, const VTermScreenCell *cells, void *user)
{
    Term *t = user;
    int slot;
    if (t->count == SCROLLBACK_LINES) {
        drop_line(&t->lines[t->first]);
        slot = t->first;
        t->first = (t->first + 1) % SCROLLBACK_LINES;
    } else {
        slot = (t->first + t->count) % SCROLLBACK_LINES;
        t->count++;
    }
    t->lines[slot].cols = cols;
    t->lines[slot].cells = malloc(sizeof(VTermScreenCell) * cols);
    memcpy(t->lines[slot].cells, cells, sizeof(VTermScreenCell) * cols);
    return 1;
}

static int pop_line(int cols, VTermScreenCell *cells, void *user)
{
    (void)cols; (void)cells; (void)user;
    return 0;
}

static int clear_scrollback(void *user)
{
    Term *t = user;
    for (int i = 0; i < t->count; i++) drop_line(&t->lines[(t->first + i) % SCROLLBACK_LINES]);
    t->first = t->count = 0;
    return 1;
}

static const VTermScreenCallbacks callbacks = {
    .settermprop = set_property,
    .sb_pushline = push_line,
    .sb_popline = pop_line,
    .sb_clear = clear_scrollback,
};

Term *hekhal_term_new(int rows, int cols)
{
    Term *t = calloc(1, sizeof(Term));
    t->vt = vterm_new(rows, cols);
    vterm_set_utf8(t->vt, 1);
    vterm_output_set_callback(t->vt, keep_output, t);
    t->screen = vterm_obtain_screen(t->vt);
    t->cursor_visible = 1;
    t->cursor_shape = VTERM_PROP_CURSORSHAPE_BLOCK;
    t->cursor_blink = 1;
    t->lines = calloc(SCROLLBACK_LINES, sizeof(Line));
    vterm_screen_enable_altscreen(t->screen, 1);
    vterm_screen_set_callbacks(t->screen, &callbacks, t);
    vterm_screen_reset(t->screen, 1);
    return t;
}

void hekhal_term_free(Term *t)
{
    clear_scrollback(t);
    vterm_free(t->vt);
    free(t->lines);
    free(t->out);
    free(t);
}

void hekhal_term_write(Term *t, const char *bytes, size_t length)
{
    vterm_input_write(t->vt, bytes, length);
}

size_t hekhal_term_take_output(Term *t, char *buffer, size_t capacity)
{
    size_t n = t->out_length < capacity ? t->out_length : capacity;
    memcpy(buffer, t->out, n);
    memmove(t->out, t->out + n, t->out_length - n);
    t->out_length -= n;
    return n;
}

void hekhal_term_resize(Term *t, int rows, int cols)
{
    vterm_set_size(t->vt, rows, cols);
}

/* rows, columns, cursor row, cursor column, cursor visible, alternate screen, mouse reporting, scrollback lines, cursor shape (1 block, 2 underline, 3 bar), cursor blinks */
void hekhal_term_state(Term *t, int32_t *out)
{
    int rows, cols;
    VTermPos cursor;
    vterm_get_size(t->vt, &rows, &cols);
    vterm_state_get_cursorpos(vterm_obtain_state(t->vt), &cursor);
    out[0] = rows; out[1] = cols; out[2] = cursor.row; out[3] = cursor.col;
    out[4] = t->cursor_visible; out[5] = t->alternate; out[6] = t->mouse; out[7] = t->count;
    out[8] = t->cursor_shape; out[9] = t->cursor_blink;
}

static int32_t pack_color(VTermColor c, int is_default)
{
    if (is_default) return -1;
    if (VTERM_COLOR_IS_INDEXED(&c)) return c.indexed.idx;
    return 0x1000000 | (c.rgb.red << 16) | (c.rgb.green << 8) | c.rgb.blue;
}

/* chars 0 to 5, width, attributes (bold 1, underline 2, italic 4, reverse 8, strike 16), foreground, background; -1 is the default colour */
static void pack_cell(const VTermScreenCell *cell, int32_t *out)
{
    for (int i = 0; i < VTERM_MAX_CHARS_PER_CELL; i++) out[i] = cell->chars[i];
    out[6] = cell->width;
    out[7] = (cell->attrs.bold ? 1 : 0) | (cell->attrs.underline ? 2 : 0) | (cell->attrs.italic ? 4 : 0) | (cell->attrs.reverse ? 8 : 0) | (cell->attrs.strike ? 16 : 0);
    out[8] = pack_color(cell->fg, VTERM_COLOR_IS_DEFAULT_FG(&cell->fg));
    out[9] = pack_color(cell->bg, VTERM_COLOR_IS_DEFAULT_BG(&cell->bg));
}

void hekhal_term_row(Term *t, int row, int32_t *out)
{
    int rows, cols;
    vterm_get_size(t->vt, &rows, &cols);
    for (int col = 0; col < cols; col++) {
        VTermScreenCell cell;
        VTermPos position = {row, col};
        vterm_screen_get_cell(t->screen, position, &cell);
        pack_cell(&cell, out + col * INTS_PER_CELL);
    }
}

int hekhal_term_scrollback_width(Term *t, int index)
{
    return t->lines[(t->first + index) % SCROLLBACK_LINES].cols;
}

void hekhal_term_scrollback_row(Term *t, int index, int32_t *out)
{
    Line *line = &t->lines[(t->first + index) % SCROLLBACK_LINES];
    for (int col = 0; col < line->cols; col++) pack_cell(&line->cells[col], out + col * INTS_PER_CELL);
}

/* The lines are most of what an emulator takes, forty bytes for each cell. */
void hekhal_term_drop_scrollback(Term *t)
{
    clear_scrollback(t);
    malloc_trim(0);
}

void hekhal_term_key(Term *t, int key, int modifiers)
{
    vterm_keyboard_key(t->vt, key, modifiers);
}

void hekhal_term_character(Term *t, uint32_t character, int modifiers)
{
    vterm_keyboard_unichar(t->vt, character, modifiers);
}

/* Says nothing to a program that hasn't asked for the mouse. */
void hekhal_term_wheel(Term *t, int column, int row, int down)
{
    vterm_mouse_move(t->vt, row, column, VTERM_MOD_NONE);
    vterm_mouse_button(t->vt, down ? 5 : 4, true, VTERM_MOD_NONE);
}

void hekhal_set_window_size(int descriptor, int rows, int cols)
{
    struct winsize size = {rows, cols, 0, 0};
    ioctl(descriptor, TIOCSWINSZ, &size);
}
