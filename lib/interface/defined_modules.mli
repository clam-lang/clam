(** What the modules that a `.clmi` only declares really are, for its `.clm`.

    {v
    // lib.clmi
    module type Shape {
        type Point = struct { int x; int y; };
        int sum(Point p);
    }
    module s : Shape;
    int total(s::Point* p);

    // lib.clm
    module shape = #include "shape";
    module s = shape;

    int total(shape::Point* p) {
        return s::sum({ p.x, p.y });
    }
    v}

    In `lib.clm`, `s` is only another name for `shape`, so `s::Point` is
    `shape::Point`. But `lib.clmi` was read without knowing `shape`, and it gave
    `total` a parameter of a type of its own:

    {v
                      from lib.clmi              for lib.clm
    s::Point          Struct lib.s.Point         Struct shape.Point
    total             int(lib.s.Point* )         int(shape.Point* )
    v}

    {!Interface} makes the right column from the left with this module. Other
    modules see the left one, for which `Mono` has what {!Matching} finds. *)

type t

val create : Modules.paired list -> types:Ty.slot Symbol.Map.t -> t
(** [create pairs ~types] knows the modules in [pairs], where each [declared] is
    one of the `.clmi` and [other] is what the `.clm` defines it as. [types] is
    what the `.clmi` gave for each type. *)

val symbol : t -> Symbol.t -> Symbol.t option
(** [symbol t declared] is what [declared] is in the module that defines it, as
    `shape::Point` for `s::Point`. It is [None] for what is not of a declared
    module. *)

val body :
  t -> type_of:(Symbol.t -> Ty.slot) -> Symbol.Body_id.t -> Symbol.Body_id.t
(** [body t ~type_of id] is the struct, union, enum or enum union that [id]
    really is. One that is not of a declared module stays as it is. [type_of] is
    asked for the type of a symbol that {!symbol} gave.

    A body with no name is found by the type that it is written in: after
    [type Ref = struct { int x; }*;] on both sides, it is the one that the other
    `Ref` points to. *)
