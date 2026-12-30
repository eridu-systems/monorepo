/* How long the last frames took, from one shown to the next, and how much of that was hekhal's own work. */
#include "hekhal_window.h"

enum { FRAMES = 1024 };
static double between[FRAMES], work[FRAMES];
static int shown;
static Uint64 last;

void hekhal_times_rest(void) { last = 0; }

void hekhal_times_shown(Uint64 drawn)
{
    Uint64 now = SDL_GetTicksNS();
    if (last) {
        between[shown % FRAMES] = (now - last) / 1e6;
        work[shown % FRAMES] = (drawn - last) / 1e6;
        shown++;
    }
    last = now;
}

static int SDLCALL ascending(const void *one, const void *other) { return (*(double *)one > *(double *)other) - (*(double *)one < *(double *)other); }

/* How many frames there have been in motion, and of the last ones the median and the 95th hundredth of the time between them and of the work. */
void hekhal_frames(double *told)
{
    double sorted[2][FRAMES];
    int count = SDL_min(shown, FRAMES);
    told[0] = shown;
    SDL_memcpy(sorted[0], between, sizeof between);
    SDL_memcpy(sorted[1], work, sizeof work);
    for (int kind = 0; kind < 2; kind++) {
        SDL_qsort(sorted[kind], count, sizeof(double), ascending);
        told[1 + 2 * kind] = count ? sorted[kind][count / 2] : 0;
        told[2 + 2 * kind] = count ? sorted[kind][count * 95 / 100] : 0;
    }
}
