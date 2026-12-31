(** What an editor shows when the mouse is over a name.

    {v
    the name                 what is shown
    -----------------------  ---------------------------------
    a function `twice`       int twice(int)
    a variable `copy`        Point copy
    a type `Point`           type Point = struct {
                                 int x;
                                 int y;
                             };
    a module `shape`         module shape
    the `inner` of           module inner
      `module inner : Any;`
      in a module type
    `EXIT_FAILURE` of        int EXIT_FAILURE = 1
      `<stdlib.h>`
    v} *)

val at :
  Document.t -> Linol.Lsp.Types.Position.t -> Linol.Lsp.Types.Hover.t option
(** [at doc position] is the name at [position] with its type, much as it is
    declared. It is [None] where {!Semantic.Cursor.at} finds nothing, and for a
    type or an enumerator that is declared in a function. *)
