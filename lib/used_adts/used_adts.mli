(** Finds the structs that Core uses, so that it has those and no others.

    {v
    type Point = struct { int x; int y; };
    type Line = struct { Point from; Point to; };
    type Unused = struct { long z; };

    int length(Line* line) { return line.to.x - line.from.x; }
    v}

    `length` names `Line`, and `Line` has a `Point` in it. Nothing leads to
    `Unused`. If the C had it as well, the module would be compiled again when
    `Unused` changes.

    {!Lower} asks this for the body of a functor, and {!Mono} for a module. *)

val in_core :
  find:(Symbol.Body_id.t -> Core.adt option) ->
  Core.t ->
  Core.adt Symbol.Body_id.Map.t
(** [in_core ~find core] is each struct, union and enum union that the imports,
    variables and functions of [core] name, and those that these have in them.
    The [adts] of [core] itself are not looked at.

    [find] gives the definition of one. It is [None] for a struct that a C
    header only declares, which is left out. *)

val bodies_in_core :
  find:(Symbol.Body_id.t -> Core.body option) ->
  Core.t ->
  Core.body Symbol.Body_id.Map.t
(** [bodies_in_core ~find core] is as [in_core ~find core], for the members of
    each struct and not its whole declaration, which needs every struct of the
    module to be numbered. *)

val in_types :
  find:(Symbol.Body_id.t -> Core.adt option) ->
  Core.ty list ->
  Core.adt Symbol.Body_id.Map.t
(** [in_types ~find types] is each struct, union and enum union that [types]
    name, and those that these have in them. [find] is as for {!in_core}. *)
