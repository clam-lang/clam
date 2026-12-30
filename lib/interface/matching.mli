(** Whether a module has what the module type that it is given asks for. That it
    has the names, each for the right kind of thing, is known from {!Modules}.
    This compares the types, which needs every type of the file.

    {v
    // main.clm                                     // ints.clm
    module ints = #include "ints";                  type Item = int;
    module type List {                              type Pair = struct { int a; };
        type Item;                                  Item* first() { ... }
        type Pair = struct { int a; };
        Item* first();
    }
    module m : List = ints;
    v}

    {v
    m::Item     is abstract                          so it stands for int
    m::Pair     has the members of ints::Pair        so it stands for that
    m::first    returns m::Item*, which is int*      as ints::first does
    v}

    A type must be exactly the one that is asked for, once each type of [m] is
    replaced by what it stands for. {!Mismatch} has the ways in which it can
    differ. *)

type names = {
  type_of : Symbol.t -> Ty.slot;  (** what a `type` stands for *)
  value : Symbol.t -> Interface_intf.Types.value option;
      (** a function, a variable or a constant *)
}

type known = {
  wanted : names;  (** of the module type *)
  found : names;  (** of everything, also of what is in other modules *)
  body : Symbol.Body_id.t -> Symbol.Body_id.t;
      (** which struct or enum one really is, see {!Defined_modules} *)
  structs : Ty.structs;
  enums : Ty.enums;
}
(** What is known of every name and body.

    [wanted] and [found] differ for a module that the `.clmi` declares, as
    `module s : Shape;`. In the `.clm`, `s::Point` is found to be the type of
    the module that `s` is defined as. What is wanted of that module is still
    what the `.clmi` says. *)

val run :
  known ->
  at:Source.Span.t ->
  result:Modules.t ->
  implementation:Modules.t ->
  Interface_intf.Types.realized * Source.Diagnostic.t list
(** [run known ~at ~result ~implementation] compares [result], the `m` above,
    with [implementation], which is `ints`. It gives what each type, function,
    variable, struct and enum of [result] stands for, and an error at [at] for
    each name whose type is not the one asked for.

    [result] must be an instance of the module type, with symbols and bodies of
    its own. *)

val arguments :
  known ->
  Modules.argument list ->
  Interface_intf.Types.realized * Source.Diagnostic.t list
(** [arguments known arguments] compares each argument of a functor with the
    module type of its parameter. It gives what each name of the parameters is
    in the arguments, and the errors for those that differ. A module type can
    use the parameters before it:

    {v
    module type Any {
        type Key;
    }
    module two(a : Any, b : Any<Key = a::Key>) {}
    module t = two(int_ord, text_ord);
    v}

    The `Key` of [text_ord] has to be that of [int_ord], which is an `int`. If
    it is not, the error is at [text_ord]:

    {v error: `Key` does not have the type that the module type gives it v} *)

val given_types :
  known ->
  at:Source.Span.t ->
  Modules.paired list ->
  Symbol.Body_id.t Symbol.Body_id.Map.t * Source.Diagnostic.t list
(** [given_types known ~at pairs] compares a module type with an instance of it,
    for the types that it defines and that are given all the same:

    {v
    module type Shape { type Point = struct { int x; int y; }; }
    module type Same = Shape<Point = shape::Point>;
    v}

    [pairs] is `Shape` with `Same`, as {!Modules.pair_with} gives it. The result
    is what each struct and enum of `Shape` is in `Same`, and an error at [at]
    for each type that is given and is not the same. *)
