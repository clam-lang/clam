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

type error =
  | Defined_as_itself of Symbol.Module_id.t * string list
  | Type_defined_as_itself of Symbol.t
  | Argument_defined_as_itself of Symbol.Application.argument
  | Not_available of Symbol.Module_id.t
  | Applied_in_own_body of {
      at : Symbol.Instance_id.t;
      circle : Symbol.Application.functor_ list;
    }

exception Failed of error
(** Raised by every function below that follows a name. *)

val create :
  Realized.t ->
  implementation:(Symbol.Module_id.t -> Realized.t option) ->
  own:Symbol.Module_id.t ->
  t
(** [create realized ~implementation ~own] knows what is in [realized]. It calls
    [implementation] for another module than [own], at most once for each, when
    a name of a module in it is not in [realized]. *)

val of_what_was_read : t -> t
(** [of_what_was_read t] knows what [t] knows now, and asks for no other
    implementation. {!Not_available} is raised where [t] would ask for one. *)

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

val adt : t -> Symbol.Body_id.t -> Core.adt option
(** [adt t id] is what is in the struct [id], as far as it has been read, with
    the types that [mapper t] puts in it. It is [None] for a struct that its C
    header does not define. *)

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

(** What a name in the body of a functor is, without the arguments. *)
type in_functor =
  | Defined_there of Symbol.t
      (** [checks]: each application makes one of its own *)
  | Of_parameter of Symbol.t  (** `elem::compare` *)
  | Outside of Realized.real_global  (** what the functor uses of its file *)

val global_in_functor : t -> Symbol.t -> in_functor
(** [global_in_functor t symbol] is the function or variable that [symbol] is in
    the body of its functor: `elem::compare` for `order::compare`. *)

val shown : t -> Realized.application -> Symbol.t Symbol.Map.t
(** [shown t application] is the functions and variables that [application]
    makes and that its functor shows, by what the body calls them. The result
    has `a::holds` for the `holds` of `cell`. *)

(** What a name in the body of a functor is in an application. *)
type 'global in_application =
  | Made_there of Symbol.t
      (** The application makes it, as [checks]. This is its name in the body,
          where [Defined_there] has it. *)
  | Is of 'global

val global_in_application :
  t -> Realized.application -> Symbol.t -> global in_application
(** [global_in_application t application symbol] is what [symbol], which the
    body of the functor names, is in [application]. *)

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

val applications_in_body :
  t ->
  Symbol.Application.functor_ ->
  (Symbol.Instance_id.t * Realized.application) list
(** [applications_in_body t functor_] is what the body of [functor_] applies, in
    the order in which it is written, each with the module that it makes there:
    `sorted(elem)` with `keys`. It asks for the implementation of the module if
    its interface only declares the functor. *)

val inside_application :
  t ->
  name:(Symbol.t -> Symbol.t) ->
  Realized.application ->
  Realized.application ->
  Realized.application
(** [inside_application t ~name outer inner] is [inner], which the body of a
    functor has, as it is in [outer], an application of that functor. For
    `map(int_ord)` and `sorted(elem)` it is `sorted(int_ord)`, which makes the
    functions of `a::keys`. [name] gives the symbol that a function or a
    variable of the body has in [outer]. *)

val check_functors_end : t -> Symbol.Module_id.t -> unit
(** [check_functors_end t module_id] raises {!Failed} with [Applied_in_own_body]
    if a functor of [module_id], or one that it applies, leads back to itself:

    {v
    one.clm    module f(elem : Any) { module inside = two::g(elem); }
    two.clm    module g(elem : Any) { module inside = one::f(elem); }
    v}

    Without such a circle, the applications inside an application come to an
    end. Each is of a functor further on, and there are only so many. *)

val follow_all_of : t -> Symbol.Module_id.t -> unit
(** [follow_all_of t module_id] follows every name of [module_id] to its end,
    only to raise {!Failed} if one has none. *)
