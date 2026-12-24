(** Attributes and `alignas`, none of which is implemented. *)

val attributes : Ast.attr_spec list -> Source.Diagnostic.t list
val alignas : Ast.alignas list -> Source.Diagnostic.t list
