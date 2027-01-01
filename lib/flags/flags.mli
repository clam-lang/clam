(** The options that `clamc` and `clam` both take, so that they mean the same
    and have the same help in both. *)

val repeated_option :
  string -> docv:string -> doc:string -> string list Cmdliner.Term.t
(** [repeated_option letter ~docv ~doc] is an option of one letter that can be
    given many times: with [repeated_option "l"], `-l m -l z` is [["m"; "z"]].
    [docv] is the name of the value in the help, and [doc] the text there. *)

val path : Path.t Cmdliner.Arg.conv
(** Reads an argument as a path. [Cmdliner.Arg.path] gives a string. *)

val paths : string list Cmdliner.Term.t -> Path.t list Cmdliner.Term.t
(** [paths option] is [option] with each of its values as a path. *)

val include_paths : Path.t list Cmdliner.Term.t
(** `-I DIR`: where to look for C headers, before the directories of the C
    compiler. *)

val defines : string list Cmdliner.Term.t
(** `-D MACRO` or `-D MACRO=VALUE`: what to define before every C header, as it
    is written. *)

(** What a name after `-f` stands for: [Plain x] is the name alone, as
    `-fsyntax-only`, and [With_number f] takes a number after [=], as
    `-fconstexpr-steps=100`, which gives [f 100]. *)
type 'a feature = Plain of 'a | With_number of (int -> 'a)

val features :
  (string * 'a feature) list ->
  docv:string ->
  doc:string ->
  'a list Cmdliner.Term.t
(** [features names ~docv ~doc] is `-f` with one of [names], which can be given
    many times. The result has what goes with each name that was given: with
    [[ ("syntax-only", Plain Syntax_only) ]], `-fsyntax-only` is
    [[ Syntax_only ]]. A name of [With_number] takes a number that is not
    negative, and is an error without it. *)

val verify : string
(** The name after `-f` that turns on [Core_check], which looks for mistakes of
    the compiler in the Core that it makes. It is the name that clang has for
    the verifier of LLVM's code: `-fverify-intermediate-code`. *)

val verify_doc : string
(** What the help of both commands says about it. *)

val constexpr_steps : string
(** The name after `-f` that sets how many steps the evaluation of a call of a
    `constexpr` function may take: `-fconstexpr-steps=N`, as in clang. *)

val constexpr_steps_doc : string
(** What the help of both commands says about it. *)

val constexpr_depth : string
(** The name after `-f` that sets how many calls can be nested in the evaluation
    of a call of a `constexpr` function: `-fconstexpr-depth=N`, as in clang. *)

val constexpr_depth_doc : string
(** What the help of both commands says about it. *)
