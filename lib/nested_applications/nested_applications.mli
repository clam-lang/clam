(** What the arguments of each application of a functor are, also of one that is
    in the body of another functor.

    {v
    // coll.clm
    module sorted(elem : Ord) { type Set = struct { elem::Key* first; }; }
    module map(key : Ord) { module keys = sorted(key); }

    // main.clm
    module a = coll::map(int_ord);
    v}

    Two applications are written here. A third one is made by them:

    {v
    written   sorted(key)          elem::Key is key::Key
    written   map(int_ord)         key::Key is int
    made      sorted(int_ord)      elem::Key is int
    v}

    `a::keys::Set` is the `Set` of the third. Whoever comes to that type has to
    know what `elem::Key` is in it, and no file says so. This module finds it:
    it puts [map(int_ord)] around [sorted(key)].

    `Interface` asks for this with the types of the front end, and `Mono` with
    those of Core. So ['ty] is the type of a type, and ['written] is what they
    have of an application that is written. *)

module Body_id := Symbol.Body_id
module Instance_id := Symbol.Instance_id
module Application := Symbol.Application

type 'ty given_functor = {
  applied : Application.t;
  type_made : Symbol.t -> 'ty option;
  body_made : Body_id.t -> Body_id.t option;
}
(** What is given for a functor of a parameter, as if that was defined as it.
    With

    {v
    module use(c : Collections) { module ints = c::sorted(int_ord); }
    module u = use(coll);
    v}

    [applied] is `coll::sorted(elem)`, where `elem` is the parameter that
    `Collections` has for `sorted`. The others say what a type or a struct that
    `Collections` declares for it is in that, and are [None] for one that it
    does not declare. *)

type 'ty arguments = {
  type_of : Symbol.t -> 'ty option;  (** `int` for `elem::Key` *)
  body_of : Body_id.t -> Body_id.t option;
      (** for a struct or an enum of a parameter *)
  argument_of : Instance_id.t -> Application.argument option;
      (** for a parameter, and for each module in one *)
  functor_of : Application.functor_ -> 'ty given_functor option;
      (** for a functor in a parameter *)
}
(** What the names of the parameters stand for. Each is [None] for what is not
    of a parameter that this knows. *)

type 'ty step = { abstract : Symbol.t -> 'ty; body : Body_id.t -> Body_id.t }
(** What the types and the structs in the body of a functor are in an
    application of it. *)

type ('ty, 'written) language = {
  arguments : 'written -> 'ty arguments;
  opaque : Symbol.t -> 'ty;  (** the type that is only a name *)
  substitute : 'ty step -> 'ty -> 'ty;
  real_argument : Application.argument -> Application.argument;
      (** The module that an argument really is. After [module s = int_ord;] it
          is `int_ord` for `s`. *)
  other_names : 'ty arguments;
      (** What a parameter is that no application has an argument for. In the
          `.clm`, that of a functor which the `.clmi` declares can have another
          name, and those who apply the functor only know the one of the
          `.clmi`. *)
  no_argument : what:string -> unit;
      (** This is called for a parameter that has no argument, or an application
          that is not known, before it is left as it is. It raises if that
          cannot be. *)
}
(** What this module has to know of the types. *)

type ('ty, 'written) t
(** The applications that are known. *)

val create : unit -> ('ty, 'written) t

val add :
  ('ty, 'written) t ->
  in_body_of:Application.functor_ option ->
  Application.t ->
  'written ->
  unit
(** [add t ~in_body_of id written] adds the application [id], which a file has
    in the body of the functor [in_body_of] or at the top. The [applied] of each
    functor that [written] is given has to be added too, with the arguments of
    that. *)

val inside :
  ('ty, 'written) language ->
  ('ty, 'written) t ->
  outer:Application.t ->
  'ty step
(** [inside language t ~outer] is what the body of the functor of [outer] names,
    as it is in [outer]. In the program above, with [map(int_ord)] as [outer]:

    {v
    key::Key                    int
    sorted(key)::Set            sorted(int_ord)::Set
    v}

    It goes one step. If the argument is a `s::Key` that stands for `int`, it is
    `s::Key`. *)

val argument_inside :
  ('ty, 'written) language ->
  ('ty, 'written) t ->
  outer:Application.t ->
  Application.argument ->
  Application.argument
(** [argument_inside language t ~outer argument] is what [argument], of an
    application in the body of the functor of [outer], is in [outer]: `int_ord`
    for `key`. *)

val application_inside :
  ('ty, 'written) language ->
  ('ty, 'written) t ->
  outer:Application.t ->
  Application.t ->
  Application.t
(** [application_inside language t ~outer inner] is what the application
    [inner], from the body of the functor of [outer], is in [outer]:
    [sorted(int_ord)] for [sorted(key)].

    [outer] can be in the body of a functor itself, and then so is the result:

    {v
    module outer(elem : Ord) {
        module inner(other : Ord) { module keys = sorted(other); }
        module own = inner(elem);
    }
    v}

    For [inner(elem)] and [sorted(other)] it is [sorted(elem)].

    If [inner] applies a functor of a parameter, it is an application of what
    [outer] has for that: for `use(coll)`, `c::sorted(int_ord)` is
    `coll::sorted(int_ord)`. *)
