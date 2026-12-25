(** Attributes and `alignas`. Only [[[fallthrough]]] is implemented. *)

val attributes : Ast.attr_spec list -> Source.Diagnostic.t list
(** What to report for attributes on something, where [[[fallthrough]]] has no
    meaning. *)

(** What [[[...]];] says in a block. *)
type declaration =
  | Fallthrough of Source.Span.t  (** and where it is written *)
  | Nothing

val declaration : Ast.attr_decl -> declaration * Source.Diagnostic.t list

val misplaced_fallthrough : Source.Span.t -> Source.Diagnostic.t
(** For a [[[fallthrough]]] that the next case of a `switch` does not follow. *)

val alignas : Ast.alignas list -> Source.Diagnostic.t list
