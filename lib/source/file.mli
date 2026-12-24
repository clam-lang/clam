(** Where source text comes from: a file, by its path, or text the compiler has
    built in, such as Core's prelude, which has no file and no text. *)

type t

val of_path : string -> t
val built_in : string -> t

val name : t -> string
(** The path, or the built-in text's name, for people. *)

val is_built_in : t -> bool
val equal : t -> t -> bool
val compare : t -> t -> int
