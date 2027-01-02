(** How a module differs from the module type that it is given, and the error
    for it. {!Matching} finds these, and this module puts them into words.

    The examples are of this module, which is given a module type by
    [module m : { ... } = a;]:

    {v
    // a.clm
    type Point = struct { int x; long y; };
    type Fewer = struct { int x; };
    type Colour = enum { RED, GREEN = 3 };
    type Small = enum : char { TINY };
    type Untagged = union { int i; float f; };
    int count;
    int f(int x) { return x; }
    v} *)

(** How the bodies of two structs, unions, enums or enum unions differ. In each,
    [wanted] is from the module type and [found] from what it is compared with.
*)
type body =
  | Enumerators
      (** [enum { RED, GREEN = 4 }] for `Colour`: a name or a value is another
      *)
  | Only_one_is_an_enum
      (** a member is an enum in one of them, and a struct in the other *)
  | Underlying of { wanted : Integer.t; found : Integer.t }
      (** [enum { TINY }] for `Small`, whose values are `int` and not `char` *)
  | Tags  (** two enum unions, whose tags have different types *)
  | Kinds  (** [struct { int i; float f; }] for `Untagged`, which is a union *)
  | Not_in_header
      (** the module has a struct of C that its header only declares *)
  | Member_names of { wanted : Ty.member list; found : Ty.member list }
      (** [struct { int x; int y; }] for `Fewer`. Their order counts too. *)
  | Member_type of { member : Ty.member; found : Ty.slot }
      (** [struct { int x; int y; }] for `Point`, where [member] is the `y` of
          the module type and [found] is `long` *)
  | Member_bits of Ty.member
      (** a bit-field with another width, or a member that is aligned in another
          way *)

type t =
  | Type of { wanted : Ty.slot; found : Ty.slot }
      (** `long count;`, where `count` is an `int`. For a `type` too. *)
  | Signature of { wanted : Ty.signature; found : Ty.signature }
      (** `int f(long x);`, where `f` takes an `int` *)
  | Function_for_abstract of { abstract : Symbol.t; signature : Ty.signature }
      (** `type Fn;`, the [abstract] one, where the module has `type Fn =
          int(int);` *)
  | Body of body
  | Not_extern  (** `extern int f(int x);`, where `f` is written in Clam *)
  | Constant_value of {
      wanted : Interface_intf.Types.constant;
      found : Interface_intf.Types.constant;
    }
      (** `constexpr int SIZE = 32;`, where the module type has `constexpr int
          SIZE = 16;`. A constant of an enum is shown as the enumerator that has
          its value. *)
  | Only_a_value
      (** `int NEXT;`, where a C header has `#define NEXT (count + 1)`. A macro
          such as `errno`, which can be assigned to, is a variable. *)
  | Only_called of { type_in_c : string }
      (** `int next(int n);`, where the `next` of a C header has a type with
          `__attribute__((ms_abi))`. *)
  | Only_extern_in_module
      (** [module type In { int f(); }], where the module has
          [module type In { extern int f(); }]. Two module types have to be the
          same. *)
  | Not_noreturn
      (** `[[noreturn]] void stop();`, where `stop` can return in the module *)
  | Only_noreturn_in_module
      (** [module type In { void stop(); }], where the module has
          [module type In { [[noreturn]] void stop(); }], as for
          [Only_extern_in_module] *)
  | Param_name of Function_declarations.name_difference
      (** `int f(int y)`, where the module type has `int f(int x);`, as
          {!Function_declarations} compares the names. The module type is the
          first declaration. *)

type functor_declared_in = Interface | Module_type

(** What the module type was compared with. The errors say "in the module" for
    the first and "in the type given for it" for the second. *)
type compared_with =
  | Implementation  (** the `a` of `module m : S = a;` *)
  | Given_type  (** the `T` of `S<N = T>`, for an `N` that `S` defines *)
  | Definition
      (** what the definition of a functor in a `.clm` shows, for a functor that
          the `.clmi` declares, or the module type `Less` of
          [module s : Less { ... }], for an `s` of the `.clmi`. The errors say
          "the interface" where they say "the module type" for those above. *)
  | Parameter_declared_in of functor_declared_in
      (** the parameter `elem` of a functor that is declared there, for the
          parameter `e` of its definition, which can ask for less. What `e` asks
          for is wanted, and yet the declaration is right: a label expects its
          type. *)

val diagnostic :
  name:string ->
  compared_with:compared_with ->
  counterparts:Ty.substitution ->
  enums:Ty.enums ->
  at:Source.Span.t ->
  t ->
  Source.Diagnostic.t
(** [diagnostic ~name ~compared_with ~counterparts ~enums ~at mismatch] is the
    error for what the module type calls [name], at the span [at] of what is
    given for it:

    {v
    error: `Point` is not defined as in the module type
        +- main.clm:6:58
      6 |  module m3 : { type Point = struct { int x; int y; }; } = a;
        |                                                           ^ has another definition
        = note: `y` is `int` in the module type, and `long` in the module
    v}

    Two types with one name are written with the modules that they are of, as
    `shape::Point` and `draw::Point`. But a type of the module type and the one
    that the module has for it are the same here. [counterparts] gives the
    second for the first, so that only what differs is seen:

    {v
    module type Sized {               module m : Sized = elem;
        type Key;
        long compare(Key a);          expected `long(Key)`, found `int(Key)`
    }
    v}

    [enums] has the enumerators of the enums of both, which name the value of a
    constant of an enum. *)
