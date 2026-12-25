(** The built-in macros that expand to expressions. *)

type conversion =
  | Cast  (** C's, in another syntax *)
  | To_enum  (** of an integer, checked to be an enumerator's value *)

val conversion : Ast.expr_macro -> conversion option
(** Which of them an invocation is of, whatever its arguments. *)

val text : conversion -> string
(** [#cast]. *)
