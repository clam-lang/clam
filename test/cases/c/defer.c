#include "clam.h"
static const char* clam_file = "defer.clm";

extern void clam_extern_done(int) CLAM_SYMBOL("done");
extern void clam_defer_order(bool);
extern void clam_defer_block();

void clam_defer_order(bool clam_0_early) {
    {
        if (clam_0_early) {
            {
                clam_extern_done(2);
            }
            {
                clam_extern_done(1);
            }
            return;
        }
    }
    clam_extern_done(0);
    {
        clam_extern_done(2);
    }
    {
        clam_extern_done(1);
    }
}

void clam_defer_block() {
    {
        clam_extern_done(0);
        {
            clam_extern_done(1);
        }
    }
    clam_extern_done(2);
}

