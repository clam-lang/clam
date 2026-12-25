(** A path in the filesystem, absolute or relative, after Rust's [std::path].
    Nothing here looks at the filesystem: {!Fs} does.

    A path has no empty or [.] components and no trailing slash, so two ways of
    writing one path are equal: [./a//b/] is [a/b]. [..] is kept, since what it
    means depends on symlinks. *)

type t

val here : t
(** The directory that a relative path is from, [.]. *)

val of_string : string -> t
val to_string : t -> string
val pp : Format.formatter -> t -> unit

val join : t -> t -> t
(** The second path, taken from the first: the second alone if it is absolute.
*)

val ( / ) : t -> string -> t
(** {!join} with a path written out. *)

val parent : t -> t option
(** The directory it is in: {!here} for a relative path of one component, and
    [None] for {!here} and [/]. *)

val file_name : t -> string option
(** The last component, unless there is none or it is [..]. *)

val file_stem : t -> string option
(** The file name without what follows its last dot, unless that dot starts it:
    [a.test] for [a.test.ml], and the whole of [.bashrc]. *)
