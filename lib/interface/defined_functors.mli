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
  given_functors : Modules.defined_by_another list;
      (** what each functor in its parameters is in those of the `.clmi` *)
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

(** What the names of the parameters are in the arguments of an application. *)
type arguments =
  | Of_another_file of Interface_intf.Types.application
  | Of_this_file of {
      pairs : Modules.paired list;
          (** each parameter with its argument, whose types are not known yet *)
      argument_of : Symbol.Application.argument Symbol.Instance_id.Map.t;
          (** which argument each parameter has, and each module in one *)
      functors : Modules.defined_by_another list;
          (** what each functor in the parameters is in the arguments *)
    }

val here : loaded:Modules.Loaded.t -> Modules.application -> arguments
(** [here ~loaded application] is [Of_this_file] for an application in this
    file. *)

type application = {
  application_id : Symbol.Application.t;
      (** with the modules that this file defines in the place of those that the
          `.clmi` declares *)
  in_body_of : Symbol.Application.functor_ option;
  arguments : arguments;
}

val create :
  loaded:Modules.Loaded.t ->
  defined list ->
  types:Ty.slot Symbol.Map.t ->
  applications:application list Lazy.t ->
  real_argument:(Symbol.Application.argument -> Symbol.Application.argument) ->
  real_application:(Symbol.Application.t -> Symbol.Application.t) ->
  t
(** [create ~loaded functors ~types ~applications ~real_argument
     ~real_application] knows the [functors] that the file defines, which
    reaches those in [loaded]. [types] is what the `.clmi` gave for each type.
    [applications] is each application that is written in this file and in those
    that it includes. There can be thousands, so it is only asked for once a
    type needs one. [real_argument] is {!Defined_modules.argument}, and
    [real_application] is {!Defined_modules.application}. *)

val makes_any : t -> bool
(** [makes_any t] is whether there is a functor in [t]. If not, every type is
    what the other files say. *)

val definition_of : t -> Symbol.t -> Source.Span.t option
(** [definition_of t symbol] is where the file defines the functor whose
    application [symbol] is from. It is [None] for a type of no application, and
    if [t] does not have the functor. *)

val in_application : t -> in_file -> Symbol.Application.t -> Ty.substitution
(** [in_application t in_file application_id] is what the types and the structs
    in the body of a functor are in an application of it, for this file. The
    functor can be one of another file, whose body applies one of [t]:

    {v
    // user.clm
    module g(x : Ord) { module q = coll::cell(x); }

    // coll.clm
    module b = user::g(int_ord);       `b::q::Cell` is the struct of `cell`
    v}

    `user.clm` has `cell(x)`, and `cell(int_ord)` need not be in any file. *)

val type_of : t -> in_file -> Symbol.t -> Ty.slot option
(** [type_of t in_file symbol] is what [symbol], a type of an application, is by
    the definitions in [t]. It is [None] if they say nothing new of it. *)

val body : t -> in_file -> Symbol.Body_id.t -> Symbol.Body_id.t option
(** [body t in_file id] does for a struct or an enum what {!type_of} does for a
    type. *)
