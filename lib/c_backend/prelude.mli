(** The C source that does not depend on the program, from the files of the same
    names here. *)

val header : string
(** `clam.h`, which every file includes: the operations that C leaves undefined
    in some cases, as functions that check for them. *)

val runtime : string
(** `runtime.c`: what those functions call when a check fails. It is apart from
    the header so that the modules include no C headers, whose declarations
    could conflict with a program's own [extern] ones. *)
