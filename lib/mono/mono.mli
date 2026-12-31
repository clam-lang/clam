(** The phase between [Lower] and the backend. It puts what a module is made
    from in the place of what its module type calls it.

    {v
    Lower        Core, in which s has a Point and a sum of its own
      |
      |  Core, and Lower.realized: what each of them really is
      v
    Mono         Core, in which there are only those of shape
      |
      v
    C_backend
    v}

    {1 Two names for one function}

    This is a program of two modules:

    {v
    // shape.clm
    type Point = struct { int x; int y; };
    int sum(Point* p) {
        return p.x + p.y;
    }

    // main.clm
    module shape = #include "shape";
    module type Shape {
        type Point = struct { int x; int y; };
        int sum(Point* p);
    }
    module s : Shape = shape;

    int main() {
        s::Point own = { 3, 4 };
        shape::Point other = { 5, 6 };
        return s::sum(&own) - shape::sum(&other);
    }
    v}

    For every phase before this one, `s` has a `Point` and a `sum` of its own.
    `s::Point` and `shape::Point` are two types, so `shape::sum(&own)` is an
    error. But only `shape` has code, and this is what the Core has to end up
    with. {!run} gets

    {v
    type shape::Point@13 = struct { int; int; };
    type main::Point@70 = struct { int; int; };

    import int sum(shape::Point@13* );
    import int s::sum(main::Point@70* );

    int main() {
      main::Point@70 own;
      own = (main::Point@70){3, 4};
      shape::Point@13 other;
      other = (shape::Point@13){5, 6};
      main::Point@70* %2 = &own;
      int %3 = s::sum(%2);
      shape::Point@13* %4 = &other;
      int %5 = sum(%4);
      int %6 = %3 - %5;
      return %6;
    }
    v}

    and gives

    {v
    type Point = struct { int; int; };

    import int sum(Point* );

    int main() {
      Point own;
      own = (Point){3, 4};
      Point other;
      other = (Point){5, 6};
      Point* %2 = &own;
      int %3 = sum(%2);
      Point* %4 = &other;
      int %5 = sum(%4);
      int %6 = %3 - %5;
      return %6;
    }
    v}

    One struct and one import are left, both of `shape`. Nothing is called
    through anything else, so a module type costs nothing when the program runs.
    The numbers after `Point` are gone because the name now stands for only one
    thing.

    This is as [Core_text] prints it, except that a comment in OCaml needs the
    space in [* )]. It names a struct by its file, so `s::Point` is
    [main::Point@70] in the first one.

    {1 A module that only its own file says}

    A `.clmi` can have `module s : Shape;`, and then only the `.clm` beside it
    says which module that is. This is the one phase that can look there. It
    asks for that file when the Core uses a name of `s`, or when a module of the
    file itself is made from `s`.

    {1 The code of functors}

    The code of a functor is made here too, once for each application.
    [Instance] puts what the names of an application really are in the body of
    the functor. *)

module Realized = Realized
module Instance = Instance

type named_module = Lookup.named_module = {
  module_id : Symbol.Module_id.t;
  path : string list;
}
(** A module with a module type, by its path in its file: `a::s`, or
    `a::s::inner`. *)

(** What becomes of a type that a `.clmi` leaves abstract, as with `type
    Total;`. *)
type hidden_types = Lookup.hidden_types =
  | Needed
      (** It becomes the type in the `.clm`, as the C needs that. It is an
          {!error} if there is no `.clm`. *)
  | Known_if of (Symbol.Module_id.t -> Realized.t option)
      (** This is asked for what the `.clm` says, and the type stays [Abstract]
          if the answer is [None]. That is for who only looks for errors. *)
  | Left_abstract

type error = Lookup.error =
  | Defined_as_itself of { module_ : named_module; through : named_module list }
      (** [module_] is made from itself, as `a::s` is when it is `b::t` and
          `b::t` is `a::s`. [through] has the modules that lead from it back to
          it, in order: `b::t`. *)
  | Type_defined_as_itself of { symbol : Symbol.t; through : Symbol.t list }
      (** This type of a module is made from itself, as `a::s::Q` is when it is
          a `b::t::Q*` and `b::t::Q` is `a::s::Q`. [through] has the types that
          lead from it back to it, in order: `b::t::Q`. It can be that the
          module is made from itself too. *)
  | Not_available of Symbol.Module_id.t
      (** The `.clm` of this module is needed, and has errors or is not there.
      *)
  | Type_not_available of Symbol.t
      (** The same, for this type, which the `.clmi` leaves abstract. *)
  | Applied_in_own_body of {
      at : Symbol.Instance_id.t;
      circle : Symbol.Application.step list;
    }
      (** Each step of [circle] starts from the functor that the one before it
          applies, and the last one applies the first functor. [at] is the
          module that an application in the file makes, the one that leads
          there. *)

type made = {
  written : Symbol.Instance_id.t;
      (** the module of the application in the file that led to this one *)
  application_id : Symbol.Application.t;
  applied_by : Symbol.Application.user list;
      (** The functors that led to it, the innermost first. It is [[]] for the
          application in the file itself. *)
  instance : Instance.t;
}
(** The code of one application:

    {v
    module map(elem : Ord) { module keys = sorted(elem); }
    module a = map(int_ord);

    written    application_id     applied_by
    a          map(int_ord)       []
    a          sorted(int_ord)    [Body_of map]
    v} *)

type monomorphised = {
  program : Core.t;  (** what is written in the module *)
  made : made list;
      (** for each application that was given, its code, and after it that of
          the ones inside it *)
  known_abstract_types : Symbol.Instance_id.t -> Instance.abstract_type list;
      (** the abstract types of an application in any module that was read, for
          the module that it makes. One is left out if a `.clm` says what it is
          and nothing in [program] or [made] needed that file. *)
  real_import : Core.import -> Core.import;
      (** a declaration of the module, or of one that it includes, with what
          each type in it is *)
}

val run :
  Realized.t ->
  hidden_types:hidden_types ->
  implementation:(Symbol.Module_id.t -> Realized.t option) ->
  own:Symbol.Module_id.t ->
  body_of:(Symbol.Application.functor_ -> Core.t option) ->
  applications:Symbol.Instance_id.t list ->
  Core.t ->
  (monomorphised, error) result
(** [run realized ~hidden_types ~implementation ~own ~body_of ~applications
     core] is the module [core], whose id is [own], and the code of each of the
    [applications] in it, with what each thing in [realized] stands for in its
    place, wherever one is used: in types, in calls and in what variables start
    as. [realized] is from the module and the interfaces that it sees.

    - The [adts] are the structs that the module uses, and those inside them.
      One that stands for another is not among them, and neither is one that
      nothing uses. One that the module did not see before can be.
    - An import becomes one of what is really used. It is there once, also if
      several modules are made from the same one.
    - A function of a C header has no import, so its header is added:

    {v
    import int puts(const char* );

    int main() {                          int main() {
      int %0 = puts(c"hi");                 int %0 = header::puts(c"hi");
      return %0;                            return %0;
    }                                     }
    v}

    Variables and functions that the module defines keep their names.

    [implementation] gives the same for the `.clm` of another module, or [None]
    if there is no answer. It is called at most once for each module, and only
    if a name leads there. Every name of [own] is followed, also one that [core]
    does not use.

    [applications] are the modules that applications in [own] make, by which one
    of the [applications] in [realized] each is. [body_of] gives the body of a
    functor as `Lower.functors` does, or [None] if its file has errors or is not
    there. It is not asked for a functor that is defined as another one, which
    has no body. *)

val together : Path.t -> Core.t list -> Core.t
(** [together file instances] is all of [instances] as one module, for one C
    file. [file] is the `.clm` with the applications. A struct or an import that
    several of them have is there once. *)
