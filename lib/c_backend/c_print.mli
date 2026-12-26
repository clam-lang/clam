(** {!C_ast} as text. An operator or a cast is always in parentheses, so an
    expression means the same wherever it is put. *)

val pp_commas :
  (Format.formatter -> 'a -> unit) -> Format.formatter -> 'a list -> unit

val pp_ty : Format.formatter -> C_ast.ty -> unit
val pp_expr : Format.formatter -> C_ast.expr -> unit
val pp_init : Format.formatter -> C_ast.init -> unit

val pp_string : Format.formatter -> string -> unit
(** A string literal with these bytes. *)
