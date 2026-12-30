(** A path in the filesystem, absolute or relative, after Rust's [std::path].
    Nothing here looks at the filesystem: {!Fs} does.

    A path has one way to be written, so that equal paths have equal texts. It
    has no empty component, no [.] and no slash at the end:

    {v
    of_string "./a//b/"     a/b
    of_string ""            .       the same as here
    of_string "a/../b"      a/../b
    v}

    [..] is kept. If `a` is a symbolic link, `a/..` is the directory above what
    it leads to, so only the filesystem knows what [a/../b] is. *)

type t

val here : t
(** The directory that a relative path is from, [.]. *)

val of_string : string -> t
val to_string : t -> string
val pp : Format.formatter -> t -> unit
val equal : t -> t -> bool
val compare : t -> t -> int

module Map : Map.S with type key = t
module Set : Set.S with type elt = t

val is_absolute : t -> bool
(** [is_absolute path] is whether [path] is from [/], and not from a directory
    that has to be known. *)

val join : t -> t -> t
(** [join directory path] is [path], taken from [directory]: [lib/a.clm] from
    [/src] is [/src/lib/a.clm]. An absolute [path] stays as it is. *)

val ( / ) : t -> string -> t
(** [directory / text] is [join directory (of_string text)]. *)

val relative_to : directory:t -> t -> t
(** [relative_to ~directory path] is [path] as it is written from [directory],
    with a [..] for each directory to go up:

    {v
    from /src/app     /src/app/lib/a     lib/a
                      /src/std/io        ../std/io
                      /src/app           .
    v}

    Both must be absolute and have no [..] in them, or it raises
    [Invalid_argument]. If there are symbolic links in them, the result can lead
    to another file. *)

(** {1 The parts of a path}

    {v
    path              parent      file_name     file_stem     extension
    lib/a.test.ml     lib         a.test.ml     a.test        ml
    lib               .           lib           lib           None
    .bashrc           .           .bashrc       .bashrc       None
    a/..              a           None          None          None
    .  and  /         None        None          None          None
    v} *)

val parent : t -> t option
(** [parent path] is the directory that [path] is in, which is [path] without
    its last component. It is {!here} for a relative path of one component, and
    [None] for {!here} and [/]. *)

val file_name : t -> string option
(** [file_name path] is the last component. It is [None] if there is none, or if
    it is [..]. *)

val file_stem : t -> string option
(** [file_stem path] is the file name without what follows its last dot. A dot
    that starts the name does not count, as in [.bashrc]. *)

val extension : t -> string option
(** [extension path] is what follows the last dot of the file name, without the
    dot. It is [None] where [file_stem] is the whole name. *)

val with_extension : string -> t -> t
(** [with_extension extension path] is [path] with [extension] in place of the
    one it has, or added if it has none. [extension] is given without a dot:
    [with_extension "c"] gives [lib/a.c] for [lib/a.clm]. A path with no
    {!file_name} stays as it is. *)

val without_extension : t -> t
(** [without_extension path] is [lib/a] for [lib/a.clm]. *)

val strip_prefix : prefix:t -> t -> t option
(** [strip_prefix ~prefix path] is [path] as it is written from the directory
    [prefix], or [None] if it is not in [prefix]. [lib/a.clm] from [lib] is
    [a.clm], and [lib] from itself is {!here}.

    Whole components are compared, so [ab/c] is not in [a]. A relative path is
    never in an absolute one, nor the other way round. *)
