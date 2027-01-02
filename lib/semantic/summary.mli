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

val of_referent :
  Workspace.t -> Driver.analysis -> Named.referent -> string option
(** [of_referent workspace analysis referent] is what [referent], which a name
    in the root of [analysis] stands for, is as a line of Clam, as above. A
    client that lists the names of a file gives each thing that they stand for
    its summary once, with this, and not at each name.

    It is [None] for a type that is declared in a function, a constant with an
    error, a member of a body that the check does not have, a module type that
    is not written in a file of [analysis], and a functor that is written
    nowhere that a search found. *)

val at : Workspace.t -> Path.t -> Source.Offset.t -> t option
(** [at workspace path offset] is the name at [offset] in the file at [path],
    with its summary, as {!of_referent} gives it. A name of a `using` that
    brings in several things has the summary of each, on a line of its own, as
    [int inner] and [module inner]. It is [None] where {!Name.at} finds nothing,
    where {!of_referent} has no summary, and if the file could not be checked.
*)
