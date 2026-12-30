(** Finds where a functor is written, which can be in another file than the one
    that applies it. *)

type t = { file : Driver.file; name : Token.t; params : Ast.functor_param list }

val in_file : Symbol.Application.functor_ -> Driver.file -> t list
(** [in_file functor_ file] is each declaration of [functor_] in [file]. One
    that a `.clmi` declares is there, and in the `.clm` that defines it. *)

val header : t -> string
(** [header t] is how the functor is declared, without its body:

    {v module cell(elem : Ord) v} *)
