(** The options that `clamc` and `clam` both take, as clang has them. *)

val each : string -> docv:string -> doc:string -> string list Cmdliner.Term.t
(** An option of one letter that can be given many times. *)

val include_paths : string list Cmdliner.Term.t
val defines : string list Cmdliner.Term.t
