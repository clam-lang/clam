(** Finds where a functor is written, which can be in another file than the one
    that applies it. *)

type t = { file : Driver.file; name : Token.t; params : Ast.functor_param list }

val find : Driver.file list -> Symbol.Application.functor_ -> t option
(** [find files functor_] is the declaration of [functor_], if one of [files]
    has it. *)

val header : t -> string
(** [header t] is how the functor is declared, without its body:

    {v module cell(elem : Ord) v} *)
