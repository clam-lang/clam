(** Statements, and the declarations among them. *)

val bind : State.t -> Token.t option -> Ty.slot -> Symbol.t option
(** Give a variable or a parameter its type. [None] when it has no name. *)

val body : State.t -> result:Ty.t -> Ast.block -> Typed.stmt list
(** The statements of a function that returns [result]. [Flow] is left where the
    last of them ends. *)
