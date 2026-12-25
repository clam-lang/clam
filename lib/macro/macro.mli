(** The built-in macros that expand to expressions. *)

type conversion =
  | As  (** one that loses nothing *)
  | Trunc  (** of an integer, keeping its low bits *)
  | Narrow  (** of an integer, checked to fit *)

val conversion : Ast.expr_macro -> conversion option
(** Which of them an invocation is of, whatever its arguments. *)

val text : conversion -> string
(** [#as]. *)
