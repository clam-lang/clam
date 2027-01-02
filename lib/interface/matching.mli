(** Whether a module has what the module type that it is given asks for. That it
    has the names, each for the right kind of thing, is known from {!Modules}.
    This compares the types, which needs every type of the file. A function must
    also have the names of the parameters that the module type gives it, as
    {!Function_declarations.first_name_difference} says.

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
    replaced by what it stands for. The one exception is a function, whose type
    can be a subtype of that of the member ({!Ty.is_subtype}): `int(int*? )` for
    an `int(int* )`. In a module type inside the one compared, which must be the
    same as its counterpart, it cannot. {!Mismatch} has the ways in which it can
    differ. *)

type names = {
  type_of : Symbol.t -> Ty.slot;  (** what a `type` stands for *)
  value : Symbol.t -> Interface_intf.Types.value option;
      (** a function, a variable or a constant *)
}

type known = {
  loaded : Modules.Loaded.t;  (** the files that the module reaches *)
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

val known_with : Interface_intf.Types.names -> known -> known
(** [known_with names known] is what is [known] where each type and body in
    [names] is what it stands for there: the first result of {!run}, for what is
    inside the module that this compared. *)

type mismatch = {
  declared : Symbol.t;  (** the name in the module type: `m::first` *)
  given : Symbol.t;  (** what the module has for it: `ints::first` *)
  diagnostic : Source.Diagnostic.t;
}
(** A name whose type is not the one that is asked for. *)

val run :
  known ->
  at:Source.Span.t ->
  compared_with:Mismatch.compared_with ->
  result:Modules.t ->
  implementation:Modules.t ->
  Interface_intf.Types.names * mismatch list
(** [run known ~at ~compared_with ~result ~implementation] compares [result],
    the `m` above, with [implementation], which is `ints`. It gives what each
    type, function, variable, struct and enum of [result] stands for, and an
    error at [at] for each name whose type is not the one asked for, which
    [compared_with] puts into words.

    [result] must be an instance of the module type, with symbols and bodies of
    its own. *)

val arguments :
  compared_with:Mismatch.compared_with ->
  path:string list ->
  known ->
  Modules.argument list ->
  Interface_intf.Types.names * mismatch list
(** [arguments ~compared_with ~path known arguments] compares each argument of a
    functor with the module type of its parameter, which is an [Implementation].
    It gives what each name of the parameters is in the arguments, and the
    errors for those that differ. A module type can use the parameters before
    it:

    {v
    module type Any {
        type Key;
    }
    module two(a : Any, b : Any<Key = a::Key>) {}
    module t = two(int_ord, text_ord);
    v}

    The `Key` of [text_ord] has to be that of [int_ord], which is an `int`. If
    it is not, the error is at [text_ord]:

    {v error: `Key` does not have the type that the module type gives it v}

    For the definition of a functor that is only declared, the arguments are the
    parameters there, and [compared_with] is a [Parameter_declared_in]. In the
    errors a name then starts with [path], which is where the functor is in its
    module, and the name of the parameter: `sorted::elem::Key`. *)

val given_types :
  known ->
  at:Source.Span.t ->
  Modules.paired list ->
  Symbol.Body_id.t Symbol.Body_id.Map.t * mismatch list
(** [given_types known ~at pairs] compares a module type with an instance of it,
    for the types that it defines and that are given all the same:

    {v
    module type Shape { type Point = struct { int x; int y; }; }
    module type Same = Shape<Point = shape::Point>;
    v}

    [pairs] is `Shape` with `Same`, as {!Modules.pair_with} gives it. The result
    is what each struct and enum of `Shape` is in `Same`, and an error at [at]
    for each type that is given and is not the same. *)

val functor_definition :
  compared_with:Mismatch.compared_with ->
  path:string list ->
  known ->
  parameters:Interface_intf.Types.names ->
  Modules.functor_definition ->
  Interface_intf.Types.names * mismatch list
(** [functor_definition ~compared_with ~path known ~parameters definition]
    compares what the definition of a functor shows with what the `.clmi`, or
    the module type of the module that has it, declares that the functor makes.
    [compared_with] and [path] are for the errors, as in {!arguments}.
    [parameters] is what {!arguments} gave for the parameters of the definition.

    {v
    // coll.clmi
    module cell(elem : Ord) : { elem::Key* find(); };

    // coll.clm
    module cell(e : Any) {
        e::Key* find() { ... }
    }
    v}

    The type of `find` is right, as `e::Key` is `elem::Key`. The names in the
    result are those of the `.clmi`, each with what it is in the definition, in
    the words of that: `e::Key`, and not `elem::Key`. *)
