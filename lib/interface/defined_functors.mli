(** What the functors that a `.clmi` declares really make, for its `.clm`.

    {v
    // coll.clmi
    module type CellOf { type Cell; Cell* only(); }
    module cell(elem : Ord) : CellOf;

    // user.clm
    module a = coll::cell(int_ord);

    // coll.clm
    module user = #include "user";
    module cell(e : Ord) {
        type Cell = struct { e::Key key; };
        Cell the_only = {};
        Cell* only() { return &the_only; }
    }
    module b = cell(int_ord);
    v}

    `user::a::Cell` and `b::Cell` are one type. `user.clm` was read with the
    `.clmi` alone, so there it is the abstract `Cell` that `CellOf` has, of
    `cell(int_ord)`. In `coll.clm` it is the struct:

    {v
                       from user.clm              for coll.clm
    user::a::Cell      Abstract, of CellOf        Struct, of the body of cell
    user::a::only      Abstract*()                Struct*()
    v}

    {!Interface} makes the right column from the left with this module, as
    {!Defined_modules} does for `module s : S;`. Other modules see the left one,
    for which `Mono` has what {!Matching} finds. *)

type t

type defined = {
  functor_id : Symbol.Application.functor_;
  definition : Modules.functor_definition;
}

type in_file = {
  type_of : Symbol.t -> Ty.slot;  (** what a `type` stands for *)
  body_of_argument :
    Modules.paired list -> Symbol.Body_id.t -> Symbol.Body_id.t option;
      (** what a struct or an enum of a parameter is in the argument *)
  instantiate :
    Symbol.Body_id.t ->
    of_:Symbol.Body_id.t ->
    used_at:Source.Span.t ->
    Ty.substitution ->
    unit;
      (** as {!Elaborate.instantiate} *)
  real : Ty.substitution;
      (** what this file makes of a type that it was given, also by this module
      *)
}
(** What this module has to ask of the file, for the types that are not known
    before they are needed. *)

val create :
  defined list ->
  types:Ty.slot Symbol.Map.t ->
  applications:(Symbol.Application.t * Interface_intf.Types.names) list ->
  t
(** [create functors ~types ~applications] knows the [functors] that the file
    defines. [types] is what the `.clmi` gave for each type. [applications] is
    each application in the files that are included, with what the names of the
    parameters are in its arguments. *)

val type_of : t -> in_file -> Symbol.t -> Ty.slot option
(** [type_of t in_file symbol] is what [symbol] is, a type of an application in
    another file, if a functor of [t] makes it. It is [None] for any other. *)

val body : t -> in_file -> Symbol.Body_id.t -> Symbol.Body_id.t option
(** [body t in_file id] does for a struct or an enum what {!type_of} does for a
    type. *)
