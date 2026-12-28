(** The C source that does not depend on the program, from the files of the same
    names here.

    A check in the C of a module is a call of a function in `clam.h`. If it
    fails, that calls `clam_fail`, which is in `runtime.c`:

    {v
    the module's C      clam_index_signed(clam_1_i, 3UL, 4, 14)
                                |
    clam.h              is the index negative, or not less than 3?
                                |
    runtime.c           clam_fail(clam_file, 4, 14, "index out of bounds")
                                |
    the user sees       index_past.clm:4:14: check failed: index out of bounds
    v}

    `clam_file` is the name of the source. Each file has its own, which it gives
    a value after it includes `clam.h`. *)

val header : string
(** `clam.h`, which every file includes: the operations that C leaves undefined
    in some cases, as functions that check for them. There is one for each
    operator and type of integer, as `clam_add_int`, except for `&`, `|` and
    `^`, which C always defines. *)

val runtime : string
(** `runtime.c`: what those functions call when a check fails. It is apart from
    the header so that the modules include no C headers, whose declarations
    could conflict with a program's own [extern] ones. *)
