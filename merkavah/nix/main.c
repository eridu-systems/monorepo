/* What starts an agent's program. GHC would compile the like for each, and the C compiler for it isn't in ./release.nix. */
#include "Rts.h"

extern StgClosure ZCMain_main_closure;

int main(int argc, char *argv[])
{
    RtsConfig config = defaultRtsConfig;
    config.rts_hs_main = true;
    // Without this, memory that was given back counts as the program's until the kernel needs it.
    config.rts_opts = "--disable-delayed-os-memory-return";
    return hs_main(argc, argv, &ZCMain_main_closure, config);
}
