(** Which file module this is: the file it resolves to. *)

type t

val of_path : string -> t
(** From the absolute path of the module's file, without its extension, with
    symbolic links followed. *)

val path : t -> string

val name : t -> string
(** The file's name, for people. *)

val equal : t -> t -> bool
val compare : t -> t -> int
