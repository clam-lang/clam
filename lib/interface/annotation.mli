(** Attributes, as `[[deprecated]]`, and `alignas`. Only `[[fallthrough]]` is
    implemented. All others are reported, wherever they are written, so that
    none is ignored in silence:

    {v
    [[deprecated]] int f() {        attributes are not implemented yet
        return 1;
    }
    int g(int n) {
        [[fallthrough]];            misplaced `[[fallthrough]]`
        return n;
    }
    alignas(8) int x = 1;           `alignas` is not implemented yet
    v} *)

val attributes : Ast.attr_spec list -> Source.Diagnostic.t list
(** [attributes specs] is what to report for the attributes on a declaration, a
    parameter, a member or the like. A `[[fallthrough]]` has no meaning there,
    and is reported as misplaced. *)

(** What an attribute that stands alone, as `[[fallthrough]];`, says in a block.
*)
type declaration =
  | Fallthrough of Source.Span.t  (** and where it is written *)
  | Nothing  (** No attribute in it has a meaning. *)

val declaration : Ast.attr_decl -> declaration * Source.Diagnostic.t list
(** [declaration decl] is what [decl] says, and what to report about it: other
    attributes, or arguments as in `[[fallthrough(1)]];`. Whether the
    `[[fallthrough]]` is in a good place is for the caller to find out. *)

val misplaced_fallthrough : Source.Span.t -> Source.Diagnostic.t
(** [misplaced_fallthrough span] is the error for a `[[fallthrough]]` at [span]
    that the next case of a `switch` does not follow. *)

val alignas : Ast.alignas list -> Source.Diagnostic.t list
(** [alignas list] is an error for each of [list], as none is implemented. *)
