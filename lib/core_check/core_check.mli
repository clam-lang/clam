(** Whether the types in Core agree. It is for finding mistakes in the compiler:
    what [Lower] makes of a checked module always passes. *)

val run : Core.t -> (unit, string) result
(** The error is the first place where they do not, for people. That a variable
    is in scope where it is used, or a label, is not checked. *)
