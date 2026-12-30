/* What SDL's activity runs: hekhal's `main`, with what a desktop's environment would have given it, and touches as the mouse and the keys that hekhal knows. */
#include <HsFFI.h>
#include <Rts.h>
#include <SDL3/SDL.h>
#include <SDL3/SDL_main.h>
#include <android/log.h>
#include <pthread.h>
#include <stdlib.h>
#include <unistd.h>

extern StgClosure ZCMain_main_closure;

/* What the program writes to its standard error, which Android throws away, line by line to the log. */
static void *logged(void *from)
{
    char line[1024];
    for (FILE *stream = fdopen((int)(intptr_t)from, "r"); fgets(line, sizeof line, stream);) __android_log_write(ANDROID_LOG_WARN, "hekhal", line);
    return NULL;
}

static void log_errors(void)
{
    int ends[2];
    pthread_t thread;
    if (pipe(ends)) return;
    dup2(ends[1], STDERR_FILENO);
    pthread_create(&thread, NULL, logged, (void *)(intptr_t)ends[0]);
}

/* Sets a variable of the environment to a directory in the app's own. */
static void point(const char *variable, const char *name)
{
    char path[1024];
    SDL_snprintf(path, sizeof path, "%s/%s", SDL_GetAndroidInternalStoragePath(), name);
    SDL_CreateDirectory(path);
    setenv(variable, path, 1);
}

/* The app's assets as files, which is how the libraries read them. */
static void unpack(void)
{
    char *names = SDL_LoadFile("files", NULL), *rest;
    for (char *name = SDL_strtok_r(names, "\n", &rest); name; name = SDL_strtok_r(NULL, "\n", &rest)) {
        char path[1024];
        size_t size;
        SDL_PathInfo there;
        SDL_snprintf(path, sizeof path, "%s/%s", SDL_GetAndroidInternalStoragePath(), name);
        void *asset = SDL_LoadFile(name, &size);
        if (asset && !(SDL_GetPathInfo(path, &there) && there.size == size)) SDL_SaveFile(path, asset, size);
        SDL_free(asset);
    }
    SDL_free(names);
}

static void push_click(float x, float y)
{
    SDL_Event event = {.button = {.type = SDL_EVENT_MOUSE_BUTTON_DOWN, .button = SDL_BUTTON_LEFT, .down = true, .clicks = 1, .x = x, .y = y}};
    SDL_PushEvent(&event);
    event = (SDL_Event){.key = {.type = SDL_EVENT_KEY_DOWN, .scancode = SDL_SCANCODE_RETURN, .down = true}};
    SDL_PushEvent(&event);
}

/* A finger that moves scrolls, and one that doesn't clicks and follows what is there. Back leaves the text, or else the page. */
static bool as_desktop(void *data, SDL_Event *event)
{
    static bool moved;
    static float travelled;
    (void)data;
    if (event->type == SDL_EVENT_KEY_DOWN || event->type == SDL_EVENT_KEY_UP) {
        SDL_Window *window = SDL_GetWindowFromID(event->key.windowID);
        if (event->key.scancode == SDL_SCANCODE_AC_BACK) event->key.scancode = window && SDL_TextInputActive(window) ? SDL_SCANCODE_ESCAPE : SDL_SCANCODE_Q;
        return true;
    }
    if (event->type < SDL_EVENT_FINGER_DOWN || event->type > SDL_EVENT_FINGER_CANCELED) return true;
    SDL_Window *window = SDL_GetWindowFromID(event->tfinger.windowID);
    int width, height;
    if (!window || !SDL_GetWindowSize(window, &width, &height)) return false;
    float x = event->tfinger.x * width, y = event->tfinger.y * height, by = event->tfinger.dy * height / SDL_GetWindowDisplayScale(window);
    switch (event->type) {
    case SDL_EVENT_FINGER_DOWN: moved = false, travelled = 0; break;
    case SDL_EVENT_FINGER_MOTION:
        travelled += SDL_fabsf(by);
        if (travelled > 8) moved = true;
        if (moved) {
            SDL_Event wheel = {.wheel = {.type = SDL_EVENT_MOUSE_WHEEL, .y = by, .mouse_x = x, .mouse_y = y}};
            SDL_PushEvent(&wheel);
        }
        break;
    case SDL_EVENT_FINGER_UP: if (!moved) push_click(x, y); break;
    default: break;
    }
    return false;
}

/* Android's own threads go on drawing while an exit takes apart what they use. */
static void leave(void) { _exit(0); }

bool __real_SDL_RenderPresent(SDL_Renderer *renderer);

/* Says how long the app took to start. */
bool __wrap_SDL_RenderPresent(SDL_Renderer *renderer)
{
    static bool first = true;
    bool done = __real_SDL_RenderPresent(renderer);
    if (first) __android_log_print(ANDROID_LOG_INFO, "hekhal", "first frame after %llu ms", (unsigned long long)SDL_GetTicks());
    first = false;
    return done;
}

int main(int argc, char **argv)
{
    atexit(leave);
    log_errors();
    point("HOME", "home");
    point("TMPDIR", "temporary");
    point("HEKHAL_FONTS", "fonts");
    point("hyphenation_datadir", "hyphenation");
    unpack();
    SDL_SetHint(SDL_HINT_TOUCH_MOUSE_EVENTS, "0");
    SDL_SetHint(SDL_HINT_ANDROID_TRAP_BACK_BUTTON, "1");
    SDL_SetEventFilter(as_desktop, NULL);
    RtsConfig config = defaultRtsConfig;
    config.rts_opts_enabled = RtsOptsAll;
    config.rts_opts = "-A16m -I0 -xn";
    return hs_main(argc, argv, &ZCMain_main_closure, config);
}
