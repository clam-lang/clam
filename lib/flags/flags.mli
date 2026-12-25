(** The options that `clamc` and `clam` both take, as clang has them. *)

val each : string -> docv:string -> doc:string -> string list Cmdliner.Term.t
(** An option of one letter that can be given many times. *)

val path : Path.t Cmdliner.Arg.conv
(** `Arg.path` gives a string. *)

val paths : string list Cmdliner.Term.t -> Path.t list Cmdliner.Term.t
val include_paths : Path.t list Cmdliner.Term.t
val defines : string list Cmdliner.Term.t
