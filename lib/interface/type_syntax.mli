(** Types as they are written. A type that cannot be converted is [Ty.Error],
    with what is wrong with it. *)

val result : Ast.type_ -> Ty.t * Source.Diagnostic.t list
(** The type a function returns, which may be [void]. *)

val value : Ast.type_ -> Ty.t * Source.Diagnostic.t list
(** The type of a variable or a parameter. *)
