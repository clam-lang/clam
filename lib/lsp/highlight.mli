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
(** [at doc position] is each name in the file of [doc] that stands for what the
    name at [position] stands for, as {!Cursor.occurrences} finds them. It is
    empty if there is no name there, or the file could not be checked. None has
    a kind, as which ones are read and which are written is not known. *)
