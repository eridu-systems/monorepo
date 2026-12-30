/* For Hekhal.Native.Pool: the ink of lines that change. A letter that is there before and after goes from where it was to where it is to be, whole. What was changed
 * is ink: a drop for each pixel that has any, and what there was runs into what there will be, letter by letter. It is all in pixels. */
#include <math.h>
#include <stdlib.h>
#include <string.h>

/* As Hekhal.Native.Pool has them: where a letter is in the texture, and on its line, its part, its line, its colour, how far on the next one is, which one it is, in which size, and where its baseline is. */
typedef struct { float from_x, from_y, width, height, left, top, part, line, colour, advance, sign, size, level; } Letter;

/* How far something was from where it is to be when it set out and how fast it went, when it sets out, how fast its spring is, how damped, and how many times as fast as other ink it is ink and dries. */
typedef struct { float x, y, speed_x, speed_y, start, rate, damping, pace; } Going;

typedef struct {
    float x, y; /* where it is to be on its line */
    Going going;
    unsigned char from, to, colour;
    int line, letter; /* -1 if it has none, and only goes */
    int room; /* that it is seen in */
} Drop;

/* A letter, which goes as a whole unless its ink is loose: then that is drops, and it only has when they set out. Its left and its right each have a spring. The age is for how long it was ink when it set out. */
typedef struct { Letter letter; int line, is_loose; Going left, right; float age; int room; } Written;

typedef struct {
    int count, letters;
    Drop *drops;
    Written *bodies;
    float *quads; /* room for hekhal_pool_letters */
} Pool;

/* How all that is liquid goes, as Hekhal.Internal.Liquid has it: how fast its springs are, how damped, how much faster its front is, and how much longer a longer way takes; and how many times as fast as other ink it goes. */
typedef struct { float rate, damping, stretch, usual, near, grows, pace; } Liquid;

/* How long it takes until ink has the amount that it is to have, and from when on it sets, as it is where it is to be by then. */
static const float WELLS = 0.06f, SETS = 0.17f;

static float eased(float at)
{
    at = at < 0 ? 0 : at > 1 ? 1 : at;
    return at * at * (3 - 2 * at);
}

static float mixed(float part, float from, float to) { return from + (to - from) * part; }

/* What all that set out at a time on springs of a rate have in common by now: how much of the way and of the speed that they had is in each of both. */
typedef struct { float since, way, way_of_speed, speed_of_way, speed, part, alive; } Way;

static Way way_of(const Going *going, float time, float dries)
{
    float since = time - going->start, rate = going->rate;
    if (since < 0) return (Way){0, 1, 0, 0, 1, 0, 1};
    float pull = going->damping * rate, swing = rate * sqrtf(1 - going->damping * going->damping), fade = expf(-pull * since), turn = fade * cosf(swing * since), side = fade * sinf(swing * since) / swing;
    return (Way){since, turn + pull * side, side, -rate * rate * side, turn - pull * side, eased(since * going->pace / WELLS), 1 - eased((since * going->pace - SETS) / dries)};
}

/* Where it is by now, how fast it goes, and how alive it is. */
typedef struct { float x, y, speed_x, speed_y, alive; } Now;

static inline Now now_of(const Going *going, const Way *way)
{
    return (Now){way->way * going->x + way->way_of_speed * going->speed_x, way->way * going->y + way->way_of_speed * going->speed_y, way->speed_of_way * going->x + way->speed * going->speed_x, way->speed_of_way * going->y + way->speed * going->speed_y, way->alive};
}

/* A side of a letter that goes whole, which is alive until it is there. */
static Now side_of(const Going *going, float time, float dries)
{
    Way way = way_of(going, time, dries);
    Now now = now_of(going, &way);
    now.alive = eased(hypotf(now.x, now.y) + 0.02f * hypotf(now.speed_x, now.speed_y));
    return now;
}

/* How damped what goes so far is, in pixels: it goes no more than some pixels too far. */
static float damping_of(const Liquid *liquid, float way, float density)
{
    float much = logf(fmaxf(way / (1.5f * density), 1));
    return fmaxf(liquid->damping, much / sqrtf(9.87f + much * much));
}

/* The same, for what goes so far, in pixels. */
static Liquid travelling(Liquid liquid, float way, float density)
{
    float quickness = powf(liquid.usual / (way / density + liquid.near), liquid.grows);
    liquid.rate *= quickness, liquid.pace *= quickness;
    return liquid;
}

static Going still(const Liquid *liquid) { return (Going){0, 0, 0, 0, 0, liquid->rate, liquid->damping, liquid->pace}; }

void hekhal_pool_free(Pool *pool)
{
    free(pool->drops);
    free(pool->bodies);
    free(pool->quads);
    free(pool);
}

/* A pixel of ink that there was. */
typedef struct { float x, y, speed_x, speed_y; unsigned char mass, colour, is_had; } Source;

/* A pixel that is to be, on its line, and how far down that is. */
typedef struct { float x, y, down; int letter; unsigned char mass, is_had; } Target;

/* A letter that there was: where it is to have been, the part and the row that it is of, which of the sources are its, where its sides are by now, for how long it has been ink, and which one it was if it isn't all dry. */
typedef struct { Letter letter; int row, is_loose, first, count; Now left, right; float age; int wet; } Former;

/* Which goes where: things by their place, once across and once down, so that no two are equal. */
typedef struct { unsigned across, down; int index; } Key;

static unsigned quarters(float at) { return at < -2000 ? 0 : at > 14000 ? 64000 : (unsigned)((at + 2000) * 4); }

/* In a row that is before all that are further down. */
static Key key_of(int row, float x, float y, int index)
{
    unsigned across = quarters(x), down = quarters(y);
    return (Key){(unsigned)row << 16 | across, down << 16 | across, index};
}

static unsigned by(const Key *key, int is_across) { return is_across ? key->across : key->down; }

/* Has the first `count` be those that come first. */
static void part_at(Key *keys, int all, int count, int is_across)
{
    int low = 0, high = all - 1;
    while (low < high) {
        unsigned a = by(keys + low, is_across), b = by(keys + (low + high) / 2, is_across), c = by(keys + high, is_across);
        unsigned pivot = a < b ? (b < c ? b : a < c ? c : a) : (a < c ? a : b < c ? c : b);
        int left = low, right = high;
        while (left <= right) {
            while (by(keys + left, is_across) < pivot) left++;
            while (by(keys + right, is_across) > pivot) right--;
            if (left <= right) {
                Key key = keys[left];
                keys[left++] = keys[right], keys[right--] = key;
            }
        }
        if (count <= right) high = right;
        else if (count >= left) low = left;
        else return;
    }
}

typedef struct { int source, target; } Pair;

/* Pairs all of the sources with all of the targets: what is in the first half of the ones goes to the first half of the others, across or down, wherever they reach further, and so on in each. */
static Pair *paired(Key *sources, int from, Key *targets, int to, Pair *pairs)
{
    while (from > 1 && to > 1) {
        unsigned left = ~0u, right = 0, high = ~0u, low = 0;
        for (int index = 0; index < to; index++) {
            unsigned across = targets[index].across & 0xffff, down = targets[index].down >> 16;
            left = across < left ? across : left, right = across > right ? across : right, high = down < high ? down : high, low = down > low ? down : low;
        }
        int is_across = right - left >= low - high, half = to / 2, others = (int)((long long)from * half / to);
        others = others < 1 ? 1 : others;
        part_at(targets, to, half, is_across), part_at(sources, from, others, is_across);
        pairs = paired(sources, others, targets, half, pairs);
        sources += others, from -= others, targets += half, to -= half;
    }
    for (int index = 0; index < from || index < to; index++) *pairs++ = (Pair){sources[index < from ? index : from - 1].index, targets[index < to ? index : to - 1].index};
    return pairs;
}

/* The targets of a letter, or of some that are small. */
typedef struct { int first, count; } Glob;

/* Pairs the sources, as one reads, with the targets of globs, in their order. */
static Pair *shared(Key *sources, int from, Glob *globs, int count, Key *targets, Pair *pairs)
{
    while (count > 1 && from >= count) {
        long long all = 0, some = 0;
        for (int index = 0; index < count; index++) all += globs[index].count, some += index < count / 2 ? globs[index].count : 0;
        int others = from * some / all, half = count / 2;
        others = others < half ? half : others > from - count + half ? from - count + half : others;
        part_at(sources, from, others, 1);
        pairs = shared(sources, others, globs, half, targets, pairs);
        sources += others, from -= others, globs += half, count -= half;
    }
    for (int index = 0; index < count; index++) pairs = paired(sources + (index < from ? index : from - 1), count == 1 ? from : 1, targets + globs[index].first, globs[index].count, pairs);
    return pairs;
}

static int as_read(const void *one, const void *other)
{
    const Letter *a = *(const Letter *const *)one, *b = *(const Letter *const *)other;
    int level = lroundf(a->level), others = lroundf(b->level);
    return level != others ? level - others : (a->left > b->left) - (a->left < b->left);
}

static int is_same(const Letter *one, const Letter *other) { return one->sign == other->sign && fabsf(one->size - other->size) < 0.01f && one->colour == other->colour; }

/* Letters of a line that are next to each other: where they begin, and how many they are. */
typedef struct { int first, count; } Word;

static int words_of(const Letter *const *letters, int count, Word *words)
{
    int all = 0;
    for (int index = 0; index < count; index++) {
        const Letter *last = index ? letters[index - 1] : NULL, *next = letters[index];
        if (!last || lroundf(last->level) != lroundf(next->level) || next->left - last->left - last->advance > 0.12f * next->size) words[all++] = (Word){index, 0};
        words[all - 1].count++;
    }
    return all;
}

/* The row that a word is in. */
static long level_of(const Letter *const *letters, Word word) { return lroundf(letters[word.first]->level); }

static int same_words(const Letter *const *ones, Word one, const Letter *const *others, Word other)
{
    if (one.count != other.count) return 0;
    for (int index = 0; index < one.count; index++)
        if (!is_same(ones[one.first + index], others[other.first + index])) return 0;
    return 1;
}

/* What is the same in two texts, in its order: `goes` gets for each of the ones the number of the other that it is, or -1. */
#define ALIGNED(name, IS_SAME, ...)                                                                                                                        \
    static void name(__VA_ARGS__, int count, int all, int *goes)                                                                                          \
    {                                                                                                                                                      \
        for (int one = 0; one < count; one++) goes[one] = -1;                                                                                              \
        int first = 0, ends = 0;                                                                                                                           \
        while (first < count && first < all && IS_SAME(first, first)) goes[first] = first, first++;                                                        \
        while (first + ends < count && first + ends < all && IS_SAME(count - 1 - ends, all - 1 - ends)) goes[count - 1 - ends] = all - 1 - ends, ends++;   \
        int rows = count - first - ends, columns = all - first - ends;                                                                                     \
        if (!rows || !columns || (long long)rows * columns > 20000000) return;                                                                             \
        unsigned short *same = calloc((size_t)(rows + 1) * (columns + 1), sizeof *same);                                                                   \
        for (int one = rows - 1; one >= 0; one--)                                                                                                          \
            for (int other = columns - 1; other >= 0; other--) {                                                                                           \
                unsigned short *here = same + one * (columns + 1) + other, below = here[columns + 1], right = here[1];                                      \
                *here = IS_SAME(first + one, first + other) ? 1 + here[columns + 2] : below > right ? below : right;                                       \
            }                                                                                                                                              \
        for (int one = 0, other = 0; one < rows && other < columns;) {                                                                                     \
            const unsigned short *here = same + one * (columns + 1) + other;                                                                               \
            if (IS_SAME(first + one, first + other)) goes[first + one++] = first + other++;                                                                \
            else if (here[columns + 1] >= here[1]) one++;                                                                                                  \
            else other++;                                                                                                                                  \
        }                                                                                                                                                  \
        free(same);                                                                                                                                        \
    }

#define SAME_WORDS(one, other) same_words(news, words[one], olds, were[other])
ALIGNED(aligned_words, SAME_WORDS, const Letter *const *news, const Word *words, const Letter *const *olds, const Word *were)
#define SAME_LETTERS(one, other) is_same(news[one], olds[other])
ALIGNED(aligned_letters, SAME_LETTERS, const Letter *const *news, const Letter *const *olds)

/* What a pour is worked out with. */
typedef struct {
    const unsigned char *covered;
    int stride;
    const Letter *after;
    const float *offsets;
    const Liquid *liquid;
    float density, top, bottom;
    int room;
    Former *formers;
    Pool *pool;
    Source *sources;
    Target *targets;
    Key *ones, *others;
    Pair *pairs;
    Glob *globs;
    int inked; /* how many sources there are */
    int *carried; /* which letter each that there was goes on as, or -1 */
} Pour;

static int ink_at(const Pour *pour, const Letter *letter, int x, int y) { return pour->covered[((int)letter->from_y + y) * pour->stride + (int)letter->from_x + x]; }

/* The ink of a letter that there was: its drops, or its pixels where they are by now. */
static void loosen(Pour *pour, Former *former)
{
    if (former->is_loose) return;
    former->is_loose = 1, former->first = pour->inked;
    const Letter *letter = &former->letter;
    const Now *left = &former->left, *right = &former->right;
    for (int y = 0; y < letter->height; y++)
        for (int x = 0; x < letter->width; x++) {
            int ink = ink_at(pour, letter, x, y);
            float part = x / letter->width;
            if (ink) pour->sources[pour->inked++] = (Source){letter->left + x + mixed(part, left->x, right->x), letter->top + y + mixed(part, left->y, right->y), mixed(part, left->speed_x, right->speed_x), mixed(part, left->speed_y, right->speed_y), ink, letter->colour, 0};
        }
    former->count = pour->inked - former->first;
}

static Drop *new_drop(Pour *pour) { return pour->pool->drops + pour->pool->count++; }

/* The ink of some letters that there were becomes that of some that are to be, or, if there was none, each comes out of a drop; or it dries up, if there are to be none. */
static void pour_ink(Pour *pour, Former *const *olds, int old, const Letter *const *news, int new)
{
    int from = 0, to = 0, count = 0, least = lroundf(20 * pour->density * pour->density);
    for (int index = 0; index < old; index++) {
        Former *former = olds[index];
        loosen(pour, former);
        for (int source = former->first; source < former->first + former->count; source++) pour->ones[from++] = key_of(former->row, pour->sources[source].x, pour->sources[source].y, source);
    }
    int written = new;
    for (int index = 0, last = -1; index < new; index++) {
        const Letter *letter = news[index];
        /* so little doesn't become so much: the rest comes out of nothing */
        if (from == 0 || to > 6 * from + 4 * least) {
            written = index;
            break;
        }
        float down = pour->offsets[(int)letter->line];
        int begins = to;
        for (int y = 0; y < letter->height; y++)
            for (int x = 0; x < letter->width; x++) {
                int ink = ink_at(pour, letter, x, y);
                if (!ink) continue;
                pour->targets[to] = (Target){letter->left + x, letter->top + y, down, letter - pour->after, ink, 0};
                pour->others[to] = key_of(0, letter->left + x, letter->top + y + down, to), to++;
            }
        pour->pool->bodies[letter - pour->after].is_loose = 1;
        if (to == begins) continue;
        if (!count || last != (int)letter->line || pour->globs[count - 1].count >= least) pour->globs[count++] = (Glob){begins, 0};
        pour->globs[count - 1].count += to - begins, last = letter->line;
    }
    if (from && !to)
        for (int at = 0; at < from; at++) {
            const Source *source = pour->sources + pour->ones[at].index;
            *new_drop(pour) = (Drop){source->x, source->y, still(pour->liquid), source->mass, 0, source->colour, -1, -1, pour->room};
        }
    else if (from) {
        const Pair *end = shared(pour->ones, from, pour->globs, count, pour->others, pour->pairs);
        float way = 0;
        for (const Pair *pair = pour->pairs; pair < end; pair++) way = fmaxf(way, hypotf(pour->sources[pair->source].x - pour->targets[pair->target].x, pour->sources[pair->source].y - pour->targets[pair->target].y - pour->targets[pair->target].down));
        float damping = damping_of(pour->liquid, way, pour->density);
        Liquid liquid = travelling(*pour->liquid, way, pour->density);
        for (int index = 0; index < written; index++) pour->pool->bodies[news[index] - pour->after].left = still(&liquid);
        for (const Pair *pair = pour->pairs; pair < end; pair++) {
            Source *source = pour->sources + pair->source;
            Target *target = pour->targets + pair->target;
            const Letter *letter = pour->after + target->letter;
            /* one that becomes several, or several that become one */
            *new_drop(pour) = (Drop){target->x, target->y, {source->x - target->x, source->y - target->y - target->down, source->speed_x, source->speed_y, 0, liquid.rate, damping, liquid.pace}, source->is_had ? 0 : source->mass, target->is_had ? 0 : target->mass, letter->colour, letter->line, target->letter, pour->room};
            source->is_had = 1, target->is_had = 1;
        }
    }
    for (int index = written; index < new; index++) {
        const Letter *letter = news[index];
        float middle_x = letter->left + 0.15f * letter->width, middle_y = letter->top + letter->height / 2;
        for (int y = 0; y < letter->height; y++)
            for (int x = 0; x < letter->width; x++) {
                int ink = ink_at(pour, letter, x, y);
                float at_x = letter->left + x, at_y = letter->top + y, off_x = 0.85f * (middle_x - at_x), off_y = 0.65f * (middle_y - at_y);
                if (ink) *new_drop(pour) = (Drop){at_x, at_y, {off_x, off_y, 0, 0, 0, pour->liquid->rate, pour->liquid->damping, pour->liquid->pace}, 0, ink, letter->colour, letter->line, letter - pour->after, pour->room};
            }
        pour->pool->bodies[letter - pour->after].is_loose = 1, pour->pool->bodies[letter - pour->after].left = still(pour->liquid);
    }
}

/* Sets out whole from where a letter was. It is of words from one place across to another, whose front goes ahead, so that they are drawn out, but less than what isn't read. */
static void set_out(const Pour *pour, Written *body, const Former *former, float from, float to)
{
    const Letter *letter = &body->letter;
    float x = former->letter.left - letter->left, y = former->letter.level - letter->level - pour->offsets[body->line], way = hypotf(x, y) / pour->density, lead = -x / fmaxf(hypotf(x, y), 0.01f) * fminf(1, 120 / fmaxf(way, 1));
    Liquid liquid = travelling(*pour->liquid, way * pour->density, pour->density);
    for (int side = 0; side < 2; side++) {
        const Now *now = side ? &former->right : &former->left;
        float at = (letter->left + side * letter->width - from) / fmaxf(to - from, 1);
        Going *going = side ? &body->right : &body->left;
        *going = (Going){x + now->x, y + now->y, now->speed_x, now->speed_y, 0, liquid.rate * (1 + 0.4f * liquid.stretch * lead * (2 * at - 1) * fminf(1, (to - from) / (400 * pour->density))), damping_of(&liquid, way * pour->density, pour->density), liquid.pace};
    }
}

/* A letter that is there before and after goes there whole, unless it is ink already. Ink that isn't to go anywhere else goes on as it was. */
static void move(Pour *pour, Former *former, const Letter *letter, float from, float to)
{
    Written *body = pour->pool->bodies + (letter - pour->after);
    if (former->wet >= 0 && fabsf(former->letter.left - letter->left) < 0.75f && fabsf(former->letter.level - letter->level - pour->offsets[body->line]) < 0.75f) pour->carried[former->wet] = letter - pour->after;
    else if (former->is_loose) pour_ink(pour, &former, 1, &letter, 1), body->age = former->age;
    else set_out(pour, body, former, from, to);
}

/* Whether it wouldn't be seen if its baseline were there. */
static int is_hidden(const Pour *pour, const Letter *letter, float level) { return level <= pour->top || level - letter->size >= pour->bottom; }

/* A letter that goes out at the top or the bottom does so along with one that is there before and after. */
static void go_out(Pour *pour, const Former *former, const Former *beside, const Letter *there)
{
    Letter letter = former->letter;
    float down = there->level - beside->letter.level, now = letter.level + former->left.y;
    letter.top += down, letter.level += down;
    if (is_hidden(pour, &letter, now) && is_hidden(pour, &letter, letter.level)) return;
    Written *body = pour->pool->bodies + pour->pool->letters++;
    *body = (Written){letter, there->line, 0, still(pour->liquid), still(pour->liquid), 0, pour->room};
    set_out(pour, body, former, letter.left, letter.left);
}

/* And so does one that comes in. */
static void come_in(Pour *pour, const Letter *letter, const Former *beside, const Letter *there)
{
    Former former = *beside;
    former.letter = *letter, former.letter.level += beside->letter.level - there->level;
    former.left.x = former.right.x = former.left.speed_x = former.right.speed_x = 0;
    set_out(pour, pour->pool->bodies + (letter - pour->after), &former, letter->left, letter->left);
}

static int pixels_of(const Letter *letter) { return (int)letter->width * (int)letter->height; }

/* The pool of a change: from what there was `time` seconds after the last one, if any, whose lines are each so far down, are of a part and go on as another line, or -1, and are
 * all shifted; and from letters that were print. The offsets are those of the new lines, and each part has a pace and a room. What is seen is between a top and a bottom. */
Pool *hekhal_pool_pour(const unsigned char *covered, int stride, const Pool *old, float time, float dries, const float *old_lines, float shift_x, float shift_y, const Letter *before, int befores, const Letter *after, int afters, const float *offsets, int parts, const float *paces, const int *rooms, const Liquid *liquid, float density, float top, float bottom)
{
    int olds = old ? old->letters : 0, most = old ? old->count : 0, wanted = 0, widest = 0, formerly = 0;
    /* room for as much ink as could be: a loose letter may be one again, with more ink than it has drops, and the texture may be emptied meanwhile */
    for (int index = 0; index < befores; index++) most += pixels_of(before + index);
    for (int index = 0; index < olds; index++) most += pixels_of(&old->bodies[index].letter);
    for (int index = 0; index < afters; index++) wanted += pixels_of(after + index);
    Pool *pool = malloc(sizeof *pool);
    *pool = (Pool){0, afters, malloc((most + wanted + (old ? old->count : 0) + 1) * sizeof(Drop)), malloc((afters + olds + befores + 1) * sizeof(Written)), malloc(9 * (afters + olds + befores + 1) * sizeof(float))};
    Pour pour = {covered, stride, after, offsets, liquid, density, top, bottom, 0, malloc((olds + befores + 1) * sizeof(Former)), pool, malloc((most + 1) * sizeof(Source)), malloc((wanted + 1) * sizeof(Target)), malloc((most + 1) * sizeof(Key)), malloc((wanted + 1) * sizeof(Key)), malloc((most + wanted + 1) * sizeof(Pair)), malloc((afters + 1) * sizeof(Glob)), 0, malloc((olds + 1) * sizeof(int))};
    for (int index = 0; index < afters; index++) pool->bodies[index] = (Written){after[index], after[index].line, 0, still(liquid), still(liquid), 0, rooms[(int)after[index].part]};

    /* the letters that there were, and those of lines that go on */
    int *becomes = malloc((olds + 1) * sizeof *becomes), *was = malloc((olds + 1) * sizeof *was);
    for (int index = 0; index < olds; index++) {
        const Written *body = old->bodies + index;
        const float *line = old_lines + 3 * body->line;
        Letter letter = body->letter;
        float down = shift_y + line[0];
        letter.left += shift_x, letter.top += down, letter.level += down;
        becomes[index] = was[index] = pour.carried[index] = -1;
        if (line[2] >= 0) {
            pool->bodies[pool->letters] = (Written){letter, line[2], body->is_loose, body->left, body->right, body->age, body->room};
            pool->bodies[pool->letters].left.start -= time, pool->bodies[pool->letters].right.start -= time, becomes[index] = pool->letters++;
        } else if (line[1] >= 0) {
            float age = body->age + (time - body->left.start) * body->left.pace;
            letter.part = line[1], was[index] = formerly;
            /* ink that has run into its letter goes as the letter again, from where its drops are */
            int is_loose = body->is_loose && age < SETS;
            pour.formers[formerly++] = (Former){letter, 0, is_loose, 0, 0, body->is_loose ? (Now){0, 0, 0, 0, 0} : side_of(&body->left, time, dries), body->is_loose ? (Now){0, 0, 0, 0, 0} : side_of(&body->right, time, dries), age, body->is_loose && age < SETS + dries ? index : -1};
        }
    }
    for (int index = 0; index < befores; index++) pour.formers[formerly++] = (Former){before[index], 0, 0, 0, 0, {0, 0, 0, 0, 0}, {0, 0, 0, 0, 0}, 0, -1};
    for (int pass = 0; pass < 2; pass++) {
        Going last = {.start = NAN};
        Way way = {0};
        for (int index = 0; index < most && old && index < old->count; index++) {
            const Drop *drop = old->drops + index;
            Former *former = drop->letter < 0 || was[drop->letter] < 0 ? NULL : pour.formers + was[drop->letter];
            if (former && !former->is_loose && pass) continue;
            if (former && !pass) former->count++;
            if (!former && !pass && (drop->letter < 0 || becomes[drop->letter] >= 0)) {
                Drop *there = new_drop(&pour);
                *there = *drop, there->going.start -= time;
                there->x += shift_x, there->y += shift_y + (drop->line < 0 ? 0 : old_lines[3 * drop->line]);
                if (drop->letter >= 0) there->line = old_lines[3 * drop->line + 2], there->letter = becomes[drop->letter];
            }
            if (!former || (former->is_loose && !pass)) continue;
            if (drop->going.start != last.start || drop->going.damping != last.damping || drop->going.pace != last.pace) last = drop->going, way = way_of(&last, time, dries);
            Now now = now_of(&drop->going, &way);
            if (!former->is_loose) {
                Now *mean = &former->left;
                mean->x += now.x, mean->y += now.y, mean->speed_x += now.speed_x, mean->speed_y += now.speed_y;
                continue;
            }
            pour.sources[former->first + former->count++] = (Source){drop->x + now.x + shift_x, drop->y + now.y + shift_y + old_lines[3 * drop->line], now.speed_x, now.speed_y, drop->from + (drop->to - drop->from) * way.part, drop->colour, 0};
        }
        for (Former *former = pour.formers; former < pour.formers + formerly && !pass; former++) {
            int all = former->count;
            former->count = 0;
            if (former->is_loose) former->first = pour.inked, pour.inked += all;
            else if (all) former->left = former->right = (Now){former->left.x / all, former->left.y / all, former->left.speed_x / all, former->left.speed_y / all, 0};
        }
    }

    int *new_starts = calloc(parts + 2, sizeof *new_starts), *old_starts = calloc(parts + 2, sizeof *old_starts);
    const Letter **news = malloc((afters + 1) * sizeof *news), **there = malloc((formerly + 1) * sizeof *there);
    /* in the order in which one reads, as far down as they are by now */
    Letter *placed = malloc((afters + 1) * sizeof *placed);
    for (int index = 0; index < afters; index++) placed[index] = after[index], placed[index].level += offsets[(int)after[index].line], new_starts[(int)after[index].part + 2]++;
    for (int index = 0; index < formerly; index++) old_starts[(int)pour.formers[index].letter.part + 2]++;
    for (int part = 2; part < parts + 2; part++) new_starts[part] += new_starts[part - 1], old_starts[part] += old_starts[part - 1];
    for (int index = 0; index < afters; index++) news[new_starts[(int)after[index].part + 1]++] = placed + index;
    for (int index = 0; index < formerly; index++) there[old_starts[(int)pour.formers[index].letter.part + 1]++] = &pour.formers[index].letter;
    for (int part = 0; part < parts; part++) {
        qsort(news + new_starts[part], new_starts[part + 1] - new_starts[part], sizeof *news, as_read);
        qsort(there + old_starts[part], old_starts[part + 1] - old_starts[part], sizeof *there, as_read);
        for (int at = old_starts[part] + 1; at < old_starts[part + 1]; at++) ((Former *)there[at])->row = ((Former *)there[at - 1])->row + (lroundf(there[at]->level) != lroundf(there[at - 1]->level));
        widest = afters + formerly;
    }

    Word *words = malloc((afters + 1) * sizeof *words), *were = malloc((formerly + 1) * sizeof *were);
    int *goes = malloc((widest + 1) * sizeof *goes), *letter_goes = malloc((widest + 1) * sizeof *letter_goes);
    const Letter **fresh = malloc((afters + 1) * sizeof *fresh);
    Former **gone = malloc((formerly + 1) * sizeof *gone);
    char *is_gone = malloc(formerly + 1);
    for (int part = 0; part < parts; part++) {
        Liquid paced = *liquid;
        paced.rate *= paces[part], paced.pace = paces[part];
        pour.liquid = &paced, pour.room = rooms[part];
        const Letter **ones = news + new_starts[part], **others = there + old_starts[part];
        int count = words_of(ones, new_starts[part + 1] - new_starts[part], words), all = words_of(others, old_starts[part + 1] - old_starts[part], were);
        aligned_words(ones, words, others, were, count, all, goes);
        /* the words that are out of sight before or after go along with the first or the last that is there both times */
        int word = 0, other = 0, nearest = 0, furthest = count - 1;
        while (nearest < count && goes[nearest] < 0) nearest++;
        while (furthest >= 0 && goes[furthest] < 0) furthest--;
        if (nearest < count) {
            #define OLD(at) ((const Former *)others[were[at].first])
            #define NEW(at) (after + (ones[words[at].first] - placed))
            #define BESIDE(at) OLD(goes[at]), NEW(at)
            float down = NEW(nearest)->level - OLD(goes[nearest])->letter.level, down_last = NEW(furthest)->level - OLD(goes[furthest])->letter.level;
            for (; other < goes[nearest] && is_hidden(&pour, &OLD(other)->letter, OLD(other)->letter.level + down); other++)
                for (int index = 0; index < were[other].count; index++) go_out(&pour, (const Former *)others[were[other].first + index], BESIDE(nearest));
            for (; word < nearest && is_hidden(&pour, NEW(word), NEW(word)->level - down); word++)
                for (int index = 0; index < words[word].count; index++) come_in(&pour, after + (ones[words[word].first + index] - placed), BESIDE(nearest));
            for (; all - 1 > goes[furthest] && is_hidden(&pour, &OLD(all - 1)->letter, OLD(all - 1)->letter.level + down_last); all--)
                for (int index = 0; index < were[all - 1].count; index++) go_out(&pour, (const Former *)others[were[all - 1].first + index], BESIDE(furthest));
            for (; count - 1 > furthest && is_hidden(&pour, NEW(count - 1), NEW(count - 1)->level - down_last); count--)
                for (int index = 0; index < words[count - 1].count; index++) come_in(&pour, after + (ones[words[count - 1].first + index] - placed), BESIDE(furthest));
            #undef OLD
            #undef NEW
            #undef BESIDE
        }
        int end = 0;
        float from = 0, to = 0;
        while (word < count || other < all) {
            if (word < count && goes[word] == other) {
                /* what goes along with it on its line, as one */
                if (word >= end) {
                    for (end = word + 1; end < count && goes[end] == goes[end - 1] + 1 && level_of(ones, words[end]) == level_of(ones, words[word]) && level_of(others, were[goes[end]]) == level_of(others, were[other]);) end++;
                    const Letter *last = ones[words[end - 1].first + words[end - 1].count - 1];
                    from = ones[words[word].first]->left, to = last->left + last->width;
                }
                for (int index = 0; index < words[word].count; index++) move(&pour, (Former *)others[were[other].first + index], after + (ones[words[word].first + index] - placed), from, to);
                word++, other++;
                continue;
            }
            /* the words up to the next that is the same were changed */
            int first = word, first_other = other;
            while (word < count && goes[word] < 0) word++;
            other = word < count ? goes[word] : all;
            const Letter **new = ones + (first < count ? words[first].first : 0), **was = others + (first_other < all ? were[first_other].first : 0);
            int news_ = 0, was_ = 0, fresh_ = 0, gone_ = 0;
            for (int at = first; at < word; at++) news_ += words[at].count;
            for (int at = first_other; at < other; at++) was_ += were[at].count;
            aligned_letters(new, was, news_, was_, letter_goes);
            memset(is_gone, 1, was_);
            for (int at = 0; at < news_;) {
                /* letters of it that are the same stay so if they are some, or haven't moved */
                int run = 1, is_still;
                if (letter_goes[at] < 0) {
                    fresh[fresh_++] = after + (new[at++] - placed);
                    continue;
                }
                #define ACROSS(at) (new[at]->left - was[letter_goes[at]]->left)
                #define FAR_DOWN(at) (new[at]->level - was[letter_goes[at]]->level)
                while (at + run < news_ && letter_goes[at + run] == letter_goes[at] + run && fabsf(ACROSS(at + run) - ACROSS(at)) < 2 && fabsf(FAR_DOWN(at + run) - FAR_DOWN(at)) < 1) run++;
                is_still = fabsf(ACROSS(at)) < 1.5f && fabsf(FAR_DOWN(at)) < 1.5f;
                #undef ACROSS
                #undef FAR_DOWN
                for (int index = at; index < at + run; index++) {
                    if (run < 2 && !is_still) fresh[fresh_++] = after + (new[index] - placed);
                    else is_gone[letter_goes[index]] = 0, move(&pour, (Former *)was[letter_goes[index]], after + (new[index] - placed), new[at]->left, new[at + run - 1]->left + new[at + run - 1]->width);
                }
                at += run;
            }
            for (int at = 0; at < was_; at++)
                if (is_gone[at]) gone[gone_++] = (Former *)was[at];
            pour_ink(&pour, gone, gone_, fresh, fresh_);
        }
    }
    for (int index = 0; index < olds; index++)
        if (pour.carried[index] >= 0) {
            Written *body = pool->bodies + pour.carried[index];
            const Written *from = old->bodies + index;
            body->is_loose = 1, body->left = from->left, body->right = from->right, body->age = from->age, body->left.start -= time, body->right.start -= time;
        }
    for (int index = 0; index < (old ? old->count : 0); index++) {
        const Drop *drop = old->drops + index;
        if (drop->letter < 0 || pour.carried[drop->letter] < 0) continue;
        const Letter *from = &old->bodies[drop->letter].letter, *to = after + pour.carried[drop->letter];
        Drop *there = new_drop(&pour);
        *there = *drop, there->x += to->left - from->left, there->y += to->top - from->top, there->going.start -= time, there->line = to->line, there->letter = pour.carried[drop->letter], there->room = pool->bodies[there->letter].room;
    }
    free(pour.carried), free(pour.formers), free(pour.sources), free(pour.targets), free(pour.ones), free(pour.others), free(pour.pairs), free(pour.globs);
    free(becomes), free(was), free(new_starts), free(old_starts), free(news), free(there), free(placed), free(words), free(were), free(goes), free(letter_goes), free(fresh), free(gone), free(is_gone);
    return pool;
}

/* Four bytes and four others, each at most 255. */
static inline void add(unsigned char *pixel, unsigned more)
{
    unsigned there;
    memcpy(&there, pixel, 4);
    unsigned sum = (there & 0x7f7f7f7f) + (more & 0x7f7f7f7f), odd = (there ^ more) & 0x80808080, over = ((there & more) | ((there | more) & sum)) & 0x80808080;
    there = (sum ^ odd) | (over >> 7) * 255;
    memcpy(pixel, &there, 4);
}

/* Half of how much ink there is, as drops may be over each other, and that times how alive it is, how much it is on its way, and, as it is loose, how alive it is. */
static inline unsigned bytes(float all, float alive, float moves)
{
    float much = all / 2;
    unsigned lives = much * alive + 0.5f;
    return (unsigned)(much + 0.5f) | lives << 8 | (unsigned)(much * moves + 0.5f) << 16 | lives << 24;
}

/* Where the letters of a colour are by now that go whole: of each, where it is in the texture, its width and height, where its left top and its right top are, and how alive it is, as far as it is in its room, each of which has a top and a bottom in the window. */
const float *hekhal_pool_letters(Pool *pool, float time, float dries, const float *offsets, const float *rooms, float shift_x, float shift_y, int colour, int *count)
{
    float *quad = pool->quads;
    for (const Written *body = pool->bodies; body < pool->bodies + pool->letters; body++) {
        const Letter *letter = &body->letter;
        if (body->is_loose || letter->colour != colour) continue;
        Now left = side_of(&body->left, time, dries), right = side_of(&body->right, time, dries);
        float x = letter->left + shift_x, y = lroundf(letter->top + shift_y + offsets[body->line]);
        if (left.alive < 0.01f) left = right = (Now){0, 0, 0, 0, 0};
        float above = ceilf(fmaxf(rooms[2 * body->room] - y - fminf(left.y, right.y), 0)), below = ceilf(fmaxf(y + fmaxf(left.y, right.y) + letter->height - rooms[2 * body->room + 1], 0));
        if (above + below >= letter->height) continue;
        *quad++ = letter->from_x, *quad++ = letter->from_y + above, *quad++ = letter->width, *quad++ = letter->height - above - below;
        *quad++ = x + left.x, *quad++ = y + left.y + above, *quad++ = x + letter->width + right.x, *quad++ = y + right.y + above, *quad++ = left.alive;
    }
    *count = (quad - pool->quads) / 9;
    return pool->quads;
}

/* Adds the drops of a colour that are in their rooms to pixels. The box, from the left and the top to the right and the bottom, grows to have it all. */
void hekhal_pool_draw(const Pool *pool, float time, float dries, float density, const float *offsets, const float *rooms, float shift_x, float shift_y, int colour, unsigned char *pixels, int width, int height, int box[4])
{
    int left = box[0], top = box[1], right = box[2], bottom = box[3];
    float near = 1 / (1.2f * density);
    Going last = {.start = NAN};
    Way way = {0};
    for (const Drop *drop = pool->drops; drop < pool->drops + pool->count; drop++) {
        if (drop->colour != colour) continue;
        if (drop->going.start != last.start || drop->going.damping != last.damping || drop->going.pace != last.pace) last = drop->going, way = way_of(&last, time, dries);
        Now now = now_of(&drop->going, &way);
        float mass = drop->from + (drop->to - drop->from) * way.part;
        float x = drop->x + now.x + shift_x, y = drop->y + now.y + shift_y + (drop->line < 0 ? 0 : offsets[drop->line]);
        if (mass < 0.5f || y + 0.5f < rooms[2 * drop->room] || y + 0.5f >= rooms[2 * drop->room + 1] || x < 0 || y < 0 || x >= width - 1 || y >= height - 1) continue;
        float moves = sqrtf(now.x * now.x + now.y * now.y) * near, turning = drop->from == drop->to ? 0 : 4 * way.part * (1 - way.part);
        moves = moves > turning ? moves : turning, moves = now.alive * (moves > 1 ? 1 : moves);
        int column = x, row = y;
        float across = x - column, down = y - row;
        unsigned char *pixel = pixels + 4 * (row * width + column);
        if (across == 0 && down == 0) add(pixel, bytes(mass, now.alive, moves));
        else {
            add(pixel, bytes(mass * (1 - across) * (1 - down), now.alive, moves)), add(pixel + 4, bytes(mass * across * (1 - down), now.alive, moves));
            add(pixel + 4 * width, bytes(mass * (1 - across) * down, now.alive, moves)), add(pixel + 4 * width + 4, bytes(mass * across * down, now.alive, moves));
        }
        left = column < left ? column : left, top = row < top ? row : top, right = column + 2 > right ? column + 2 : right, bottom = row + 2 > bottom ? row + 2 : bottom;
    }
    box[0] = left, box[1] = top, box[2] = right, box[3] = bottom;
}

/* Adds what is evenly inked, such as a line that is drawn. */
void hekhal_pool_fill(float alive, unsigned char *pixels, int width, int height, int left, int top, int wide, int high, int box[4])
{
    int right = left + wide > width ? width : left + wide, bottom = top + high > height ? height : top + high;
    left = left < 0 ? 0 : left, top = top < 0 ? 0 : top;
    if (left >= right || top >= bottom) return;
    for (int row = top; row < bottom; row++)
        for (int column = left; column < right; column++) add(pixels + 4 * (row * width + column), bytes(255, alive, 0));
    box[0] = left < box[0] ? left : box[0], box[1] = top < box[1] ? top : box[1], box[2] = right > box[2] ? right : box[2], box[3] = bottom > box[3] ? bottom : box[3];
}
