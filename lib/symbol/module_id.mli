(** Which file module this is: the file it resolves to. *)

type t

val of_path : Path.t -> t
(** From the absolute path of the module's file, without its extension, with
    symbolic links followed. *)

val built_in : string -> t
(** One with no file, by its name. *)

val c : t
(** What every declaration of a C header is in, as all headers share one set of
    names. *)

val text : t -> string
(** What no other module has: its path, or the name of one with no file. *)

val name : t -> string
(** The file's name, for people. *)

val equal : t -> t -> bool
val compare : t -> t -> int
