(** Which C header this is, by the path that the C compiler found it at. It is
    for a module that is made of headers and is the argument of a functor
    ({!Application}). The declarations of all headers are of one module,
    {!Module_id.c}. *)

type t

val make : path:Path.t -> file:Path.t -> t
(** [make ~path ~file] is the header at [path], which is from the working
    directory as the C compiler has it. [file] is the absolute path of the same
    header, without symbolic links. *)

val path : t -> Path.t

val file : t -> Path.t
(** [file t] is for messages, as [path t] depends on where the compiler runs. *)

val compare : t -> t -> int
(** [compare a b] compares the paths, and not the files. *)
