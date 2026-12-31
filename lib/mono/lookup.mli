(** Finds what a name of a module with a module type really is, through as many
    modules as it takes.

    {v
    // lib.clmi                        // main.clm
    module s : Shape;                  module lib = #include "lib";
                                       module t : Shape = lib::s;
    // lib.clm
    module s = shape;

    t::sum   ---->   lib::s::sum   ---->   shape::sum
            main.clm               lib.clm
    v}

    The first step is known from the module itself. The second is only in
    `lib.clm`, which is asked for when a name leads there and not before.

    So it is with a type that `lib.clmi` hides. With `type Total;` there and
    `type Total = struct { int sum; };` in `lib.clm`, the `lib::Total` of a
    function that `main` uses is that struct.

    {1 The arguments of an application}

    A type in the body of a functor is known by the arguments, and these can
    also be modules that stand for others. If `lib.clm` has `module s =
    int_ord;`, then the `Cell` of [cell(lib::s)] is that of [cell(int_ord)]:

    {v
    // user.clm                          // main.clm
    module own = cell(lib::s);           own::Cell* a = user::get();
    own::Cell* get();                    lib::u::C* b = lib::u::get();
    // lib.clm
    module s = int_ord;
    module u = user;
    v}

    Here `lib::u::get` is `user::get`. `lib.clm` knows what `s` is, so there it
    gives a pointer to the `Cell` of [cell(int_ord)], and in `user.clm` one to
    that of [cell(lib::s)]. For `main` they have to be one type. *)

type t
type named_module = { module_id : Symbol.Module_id.t; path : string list }

type error =
  | Defined_as_itself of { module_ : named_module; through : named_module list }
  | Type_defined_as_itself of { symbol : Symbol.t; through : Symbol.t list }
  | Not_available of Symbol.Module_id.t
      (** the implementation that says what a module or a functor is *)
  | Type_not_available of Symbol.t
      (** the same, for a type that a `.clmi` leaves abstract *)
  | Applied_in_own_body of {
      at : Symbol.Instance_id.t;
      circle : Symbol.Application.step list;
    }

exception Failed of error
(** Raised by every function below that follows a name. *)

(** What becomes of a type that a `.clmi` leaves abstract. *)
type hidden_types =
  | Needed
      (** It is what the implementation says, and {!Type_not_available} is
          raised if that is not there. *)
  | Known_if of (Symbol.Module_id.t -> Realized.t option)
      (** This is asked for the implementation, and the type stays [Abstract] if
          the answer is [None]. *)
  | Left_abstract

val create :
  Realized.t ->
  hidden_types:hidden_types ->
  implementation:(Symbol.Module_id.t -> Realized.t option) ->
  own:Symbol.Module_id.t ->
  t
(** [create realized ~hidden_types ~implementation ~own] knows what is in
    [realized]. It calls [implementation] for another module than [own], at most
    once for each, when a name of a module in it is not in [realized]. *)

val of_what_was_read : t -> t
(** [of_what_was_read t] knows what [t] knows now, and asks for no other
    implementation. {!Not_available} is raised where [t] would ask for one, but
    a type that only its implementation knows stays [Abstract]. *)

val application : t -> Symbol.Instance_id.t -> Realized.application option
(** [application t instance_id] is the application that makes the module
    [instance_id], in any module that was read. *)

type global = {
  global : Core.global;
  header : C_include.entity option;  (** the one that has it, if it is C's *)
}
(** What a function or a variable really is. *)

val global : t -> Symbol.t -> global
(** [global t symbol] is the function or variable that [symbol] is. One that an
    application of a functor makes, as `a::holds`, is itself. *)

val mapper : t -> Core_map.mapper
(** [mapper t] puts what each type, struct and global is in its place. *)

val structs :
  ?own:(Symbol.Body_id.t -> Core.adt option) -> t -> Aggregates.definitions
(** [structs ~own t] has each struct that has been read, with the types that
    [mapper t] puts in it, and first of all those that [own] has. A struct that
    its C header does not define is not there.

    One that was known when [t] was created, or is in [own], is whole wherever
    it is used. Any other is hidden in the implementation of another module. If
    only pointers lead to that, its declaration is enough. To give the whole can
    take one more implementation, for a type in it that is hidden too. *)

(** {1 The body of a functor}

    A name in there can be one of a parameter, or of a module in the body, such
    as [order] in

    {v
    module cell(elem : Ord) {
        module order : Ord = elem;
        int checks = 0;
        ...
    }
    v}

    So it is followed in the body first, and then from the argument on:

    {v
    order::compare   ---->   elem::compare   ---->   int_ord::compare
                the body                the argument
    v} *)

type made_module
(** A module that an application of a functor makes. After

    {v
    // coll.clm                               // main.clm
    module outer(elem : Ord) {                module coll = #include "coll";
        int count = 0;                        module a = coll::outer(int_ord);
        module inner(other : Ord) {           module p = a::inner(int_ord);
            int bump() { return ++count; }
        }
    }
    v}

    the functor `a::inner` uses what is in `a`: the `bump` of `p` changes
    `a::count`. So `p` knows which module its functor is in.

    With

    {v
    module use(c : Collections) { module ints = c::sorted(int_ord); }
    module u = use(coll);
    v}

    `u::ints` is a module without code, as `c::sorted` has no body. In it is the
    one that `coll::sorted` makes: see {!modules_in_body}. *)

val made_module :
  ?inside:made_module -> t -> Symbol.Instance_id.t -> made_module
(** [made_module t instance_id] is the module [instance_id], which can be of any
    file that was read. With [inside], it can also be one that the body of the
    functor of [inside] makes. *)

val application_id : made_module -> Symbol.Application.t
(** [application_id made] says which types [made] has. For `u::ints` it is
    `coll::sorted(int_ord)`. *)

val applied_by : made_module -> Symbol.Application.user option
(** [applied_by made] is the functor that applies the one of [made], or [None]
    at the top of a file. *)

val abstract_types : made_module -> Symbol.t list
(** [abstract_types made] is the types that the functor of [made] shows with no
    definition, by their names there. *)

val is_of_given_functor : made_module -> bool
(** [is_of_given_functor made] is whether the functor of [made] is one of a
    parameter, as for `m::box(ints)` in the body of `use(m : Boxes)`. It then
    has nothing of its own. {!modules_in_body} gives the module that it stands
    for, which the functor in the argument makes. *)

val name : made_module -> Symbol.t -> Symbol.t
(** [name made symbol] is what the function or variable [symbol], which the body
    of the functor defines, is called in [made]: `a::count` for the `count` of
    `outer`. One that the module type of the functor hides has a name too, which
    {!Symbol.instantiate} makes, and so have the elements of
    [int[] all = { 4, 5 };], which have none in the source. So another file that
    applies `a::inner` finds the variable of `a`. *)

val has_body : t -> made_module -> bool
(** [has_body t made] is whether the functor of [made] has a body, and so [made]
    has code. It has none if it is another functor: `lib::max` after `module max
    = impl::max;`, `c::sorted` after `module c : Collections = coll;`, or a
    functor of a parameter. What {!modules_in_body} gives for it is then the
    module that the other functor makes. *)

val global_in_module : t -> made_module -> Symbol.t -> global
(** [global_in_module t made symbol] is what [symbol], which the body of the
    functor names, is in [made]. *)

val mapper_of_application :
  t -> Symbol.Application.t -> global:(Symbol.t -> global) -> Core_map.mapper
(** [mapper_of_application t application_id ~global] is {!mapper} for Core that
    has the names of the body of a functor. [global] says what each function and
    variable is. *)

(** {1 Applications in the body of a functor}

    {v
    module map(elem : Ord) {
        module keys = sorted(elem);
        void add(keys::Set* set, elem::Key key) { keys::insert(set, key); }
    }
    module a = map(int_ord);
    v}

    `map` has the application `sorted(elem)`. In `a` it is `sorted(int_ord)`,
    and makes the functions of `a::keys`. *)

val modules_in_body : t -> made_module -> made_module list
(** [modules_in_body t made] is what the body of the functor of [made] applies,
    in the order in which it is written, as it is in [made]. For `a` it is
    `a::keys`. It asks for the implementation of the module with the functor if
    its interface only declares that.

    What a functor in the body applies is not there, as nothing is made for that
    before it is applied itself. *)

val check_functors_end : t -> Symbol.Module_id.t -> unit
(** [check_functors_end t module_id] raises {!Failed} with [Applied_in_own_body]
    if a functor of [module_id], or one that it applies, leads back to itself:

    {v
    one.clm    module f(elem : Any) { module inside = two::g(elem); }
    two.clm    module g(elem : Any) { module inside = one::f(elem); }
    v}

    A functor that is in an argument leads on too, as the functor around it can
    apply it. Without such a circle, the applications inside an application come
    to an end. The reason is in [docs/internals/mono.md], "The queue comes to an
    end".

    A functor also leads to all that the functors in its body apply, though
    nothing is made of these before they are applied. So `inner` in the body of
    `outer` cannot lead to `outer`, as it cannot name it either. *)

val follow_all_of : t -> Symbol.Module_id.t -> unit
(** [follow_all_of t module_id] follows every name of [module_id] to its end,
    only to raise {!Failed} if one has none. *)
