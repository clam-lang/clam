(** C source that does not depend on the program. *)

val text : string
(** What every module's C starts with: the operations that C leaves undefined in
    some cases, as functions that check for them. *)

val runtime : string
(** What those functions call when a check fails. It is apart from the modules
    so that they include no C headers, whose declarations could conflict with a
    program's own [extern] ones. *)
