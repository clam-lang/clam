(** What an editor marks in a file when the cursor is on a name: the other names
    there that stand for the same thing.

    {v
    int area(shape::Point* p) {
        auto copy = *p;                      the cursor on `copy`
             ----
        return shape::sum(p) + copy.x;
                               ----
    }
    v} *)

val at :
  Document.t ->
  Linol.Lsp.Types.Position.t ->
  Linol.Lsp.Types.DocumentHighlight.t list
(** [at doc position] is each name in the file of [doc] that is spelled like the
    name at [position] and is the same thing, as {!Identity.same} says: the
    `a::checks` and `b::checks` of two instances of one functor are, and the
    `compare` of two parameters with one module type are not. It is empty if
    there is no name there, or the file could not be checked. None has a kind,
    as which ones are read and which are written is not known. *)
