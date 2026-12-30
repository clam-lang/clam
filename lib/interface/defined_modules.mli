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

    A type that a functor makes for `s` is the one that it makes for `shape` in
    the same way. If another file has `module a = cell(lib::s);`, then in
    `lib.clm` the `Cell` of [cell(lib::s)] is that of [cell(shape)].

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

val declared_type : t -> Symbol.t -> Ty.slot option
(** [declared_type t declared] is what the `.clmi` gave for [declared], as
    `Struct lib.s.Point` for `s::Point`. It is [None] for what is not of a
    declared module. *)

val arguments : t -> Symbol.Application.argument Symbol.Instance_id.Map.t
(** [arguments t] is what each declared module is as the argument of a functor:
    `shape` for `s`. *)

val argument : t -> Symbol.Application.argument -> Symbol.Application.argument
(** [argument t written] is the module that defines [written], if that is a
    declared module, and [written] if it is not. *)

val application : t -> Symbol.Application.t -> Symbol.Application.t
(** [application t written] is [written] with the modules that define its
    arguments in their place. *)

val applied_symbol : t -> Symbol.t -> Symbol.t
(** [applied_symbol t symbol] is [symbol] with the modules that define the
    arguments of its application in their place. It is [symbol] if that has no
    application, or none of its arguments is a declared module. *)

val applied_body : t -> Symbol.Body_id.t -> Symbol.Body_id.t
(** [applied_body t id] does for a struct or an enum what {!applied_symbol} does
    for a symbol. *)

val body :
  t -> type_of:(Symbol.t -> Ty.slot) -> Symbol.Body_id.t -> Symbol.Body_id.t
(** [body t ~type_of id] is the struct, union, enum or enum union that [id]
    really is. One that is neither of a declared module nor made by applying a
    functor to one stays as it is. [type_of] is asked for the type of a symbol
    that {!symbol} gave. See {!Counterparts.body}. *)
