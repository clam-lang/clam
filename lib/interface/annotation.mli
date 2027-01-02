(** `alignas(8) int x = 1;`, which is not implemented yet. The attributes, as
    `[[deprecated]]`, are in {!Attributes}. *)

val alignas : Ast.alignas list -> Source.Diagnostic.t list
(** [alignas list] is an error for each of [list], as none is implemented. *)
