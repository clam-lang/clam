(** {!C_ast} as text.

    An operator or a cast is always in parentheses, so an expression means the
    same wherever it is put, and nothing that makes one has to think of
    precedence:

    {v
    bool clam_4_tmp = (clam_1_n < clam_0_limit);
    int clam_7_tmp = ((int)(~clam_6_tmp));
    v} *)

val pp_commas :
  (Format.formatter -> 'a -> unit) -> Format.formatter -> 'a list -> unit
(** [pp_commas pp ppf items] writes each of [items] with [pp], and `, ` between
    them. *)

val pp_ty : Format.formatter -> C_ast.ty -> unit

val pp_params : Format.formatter -> C_ast.ty list * bool -> unit
(** [pp_params ppf (params, is_variadic)] writes the parameters of a function in
    their parentheses: `(int, ...)`. *)

val pp_declaration : Format.formatter -> C_ast.ty * string -> unit
(** [pp_declaration ppf (ty, name)] declares [name] as a [ty], without a `;`.
    The name of a pointer to a function is in the middle of its type: `int (
    *clam_0_f)(int)`. *)

val pp_expr : Format.formatter -> C_ast.expr -> unit
(** [pp_expr ppf expr] writes [expr]. A number has the suffix of its type: `5L`
    for a `long`. *)

val pp_init : Format.formatter -> C_ast.init -> unit

val pp_string : Format.formatter -> string -> unit
(** [pp_string ppf bytes] writes a string literal with these bytes, in quotes
    and with escapes where C needs them. *)
