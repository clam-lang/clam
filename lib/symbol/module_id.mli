(** Which file module this is. The `.clm` and the `.clmi` of a module are one
    module, and so are two paths that lead to one file:

    {v
    #include "shape"         in /home/me/app/main.clm
    #include "../shape"      in /home/me/app/ui/draw.clm

    both are shape, when the project is in /home/me/app
    v}

    A few modules have no file: the one that all C headers are in, the prelude,
    and the one that the compiler makes to evaluate a constant. *)

type t

val of_path : Path.t -> t
(** [of_path path] is the module whose files are [path] with `.clm` and `.clmi`
    after it. [path] is from the root of the project, and must be made from a
    path with no symbolic links in it, or one file would be two modules. It is
    not absolute, as {!text} is a part of the names in the C, and those must not
    depend on where a project is. *)

val built_in : string -> t
(** [built_in name] is the module with this name that has no file, as
    ["<constant>"]. It is never equal to one of [of_path]. *)

val c : t
(** [c] is the module of every declaration in a C header. All headers share one
    set of names in C, so `size_t` from two of them is one type. *)

val text : t -> string
(** [text t] is a text that no other module has: its path, or for one with no
    file its name after a `/`, which no path from the root starts with. The C
    backend makes the names of functions from it, as two modules in different
    directories can both be called `shape`. *)

val name : t -> string
(** [name t] is the last part of the path, as `shape`, or the name of one with
    no file. It is for messages, as another module can have it too. *)

val equal : t -> t -> bool
val compare : t -> t -> int
