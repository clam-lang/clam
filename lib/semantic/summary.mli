(** What a name stands for, as a line of Clam: much as it is declared, with its
    type. An editor shows it when the mouse is over the name.

    {v
    the name                 its summary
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

type t = {
  span : Source.Span.t;  (** the name *)
  text : string;  (** what it stands for, as above *)
}

val at : Workspace.t -> Path.t -> Source.Offset.t -> t option
(** [at workspace path offset] is the name at [offset] in the file at [path],
    with its summary. It is [None] where {!Name.at} finds nothing, for a type or
    an enumerator that is declared in a function, and if the file could not be
    checked. *)
