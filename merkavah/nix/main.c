/* What starts an agent's program. GHC would compile the like for each, and the C compiler for it isn't in ./release.nix. */
#include "Rts.h"

extern StgClosure ZCMain_main_closure;

int main(int argc, char *argv[])
{
    RtsConfig config = defaultRtsConfig;
    config.rts_hs_main = true;
    return hs_main(argc, argv, &ZCMain_main_closure, config);
}
