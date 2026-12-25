(** The options that `clamc` and `clam` both take. *)

val each : string -> docv:string -> doc:string -> string list Cmdliner.Term.t
(** An option of one letter that can be given many times. *)

val path : Path.t Cmdliner.Arg.conv
(** `Arg.path` gives a string. *)

val paths : string list Cmdliner.Term.t -> Path.t list Cmdliner.Term.t
val include_paths : Path.t list Cmdliner.Term.t
val defines : string list Cmdliner.Term.t

val features :
  (string * 'a) list -> docv:string -> doc:string -> 'a list Cmdliner.Term.t
(** `-f` with one of these names, which can be given many times. *)

val verify : string
(** The name that turns on [Core_check], which is clang's for the verifier of
    LLVM's code. *)

val verify_doc : string
