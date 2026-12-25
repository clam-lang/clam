#include "clam.h"
static const char* clam_file = "defer_nested.clm";

extern void clam_extern_done(int) CLAM_SYMBOL("done");
extern void clam_defer_nested_nested(bool);

void clam_defer_nested_nested(bool clam_0_b) {
    {
        if (clam_0_b) {
            {
                {
                    clam_extern_done(2);
                    {
                        clam_extern_done(1);
                    }
                }
            }
            return;
        }
    }
    clam_extern_done(3);
    {
        {
            clam_extern_done(2);
            {
                clam_extern_done(1);
            }
        }
    }
}

