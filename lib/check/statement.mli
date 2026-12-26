(** Statements, and the declarations among them. *)

val body : State.t -> result:Ty.t -> Ast.block -> Typed.stmt list
(** The statements of a function that returns [result]. [Flow] is left where the
    last of them ends. *)
