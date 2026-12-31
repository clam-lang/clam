(** Finds the structs that a function in Core needs to be run by itself.

    {v
    type Point = struct { int x; int y; };
    type Line = struct { Point from; Point to; };
    type Unused = struct { long z; };

    int length(Line* line) { return line.to.x - line.from.x; }
    v}

    `length` names `Line`, and `Line` has a `Point` in it. Nothing leads to
    `Unused`, so nobody has to convert it to Core.

    {!Lower.function_alone} asks this. {!Aggregates} finds what the C of a
    module needs, where a struct can also be only declared. *)

val bodies_in_core :
  find:(Symbol.Body_id.t -> Core.body option) ->
  Core.t ->
  Core.body Symbol.Body_id.Map.t
(** [bodies_in_core ~find core] is the members of each struct, union and enum
    union that the imports, variables and functions of [core] name, and of those
    that these have in them. The [adts] of [core] itself are not looked at.

    [find] gives the members of one. It is [None] for a struct that a C header
    only declares, which is left out. *)
