(** Whether the types in Core agree. It is for finding mistakes in the compiler:
    what [Lower] makes of a checked module always passes. *)

val run : Core.t -> (unit, string) result
(** The error is the first place where they do not, for people. Each local must
    also be in scope where it is used, and a temporary must get its value once,
    before it is read. That a label is in scope is not checked. *)
