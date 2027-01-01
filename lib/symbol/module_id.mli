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

val of_file : project_root:Path.t -> Path.t -> t
(** [of_file ~project_root file] is the module whose files are [file] with
    `.clm` and `.clmi` after it. Both paths are absolute and have no symbolic
    links in them, or one file would be two modules. Two modules are compared by
    their paths from [project_root], as {!text} is a part of the names in the C,
    and those must not depend on where a project is. *)

val file : t -> Path.t option
(** [file t] is the file that {!of_file} was given, or [None] for a module that
    has none. *)

val built_in : string -> t
(** [built_in name] is the module with this name that has no file, as
    ["<constant>"]. It is never equal to one of {!of_file}. *)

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
    no file. It is for messages. Another module can have it too, and
    {!Named_file.distinguishing_names} tells the two apart. *)

val path_from : t -> includer:t -> Path.t
(** [path_from t ~includer] is the path that an `#include` in [includer] would
    have for [t]:

    {v
    t           includer     path_from t ~includer
    ui/shape    main         ui/shape
    shape       ui/draw      ../shape
    v}

    It is for messages that are shown with [includer], as it does not depend on
    the directory that the compiler runs in. It raises if one of them has no
    file. *)

val equal : t -> t -> bool
val compare : t -> t -> int

module Set : Set.S with type elt = t
module Map : Map.S with type key = t
