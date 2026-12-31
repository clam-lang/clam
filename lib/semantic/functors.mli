(** Finds where a functor is written, which can be in another file than the one
    that applies it. *)

type t = { file : Driver.file; name : Token.t; params : Ast.functor_param list }

val in_files : Driver.file list -> t list Symbol.Application.Functor_map.t
(** [in_files files] is each declaration of a functor in [files], by the
    functor, in the order of [files] and of the text. One that a `.clmi`
    declares is there, and in the `.clm` that defines it. *)

val header : t -> string
(** [header t] is how the functor is declared, without its body:

    {v module cell(elem : Ord) v} *)
