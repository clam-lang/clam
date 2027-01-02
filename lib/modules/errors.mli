(** The errors about the names that a module declares, one function for each.

    A function makes a message and does not report it. So the same mistake reads
    the same wherever it is found. The words are those of rustc where it has the
    same error.

    {1:examples The examples}

    Below, each function has a few lines of Clam and the message that they get.
    The lines are in `main.clm`, unless there is another name above them. They
    can use these files:

    {v
    // shape.clmi, with a shape.clm that defines area
    type Point = struct { int x; int y; };
    int area(Point p);
    module type Sized {
        type T;
        int size(T* t);
    }

    // geo.h
    struct point { int x; };
    struct only { int y; };
    #define TWICE(x) ((x) * 2)
    #define OPEN {

    // main.clm
    module shape = #include "shape";
    module geo = #include "geo.h";
    v} *)

open Module_contents_intf.Types
module Diagnostic = Source.Diagnostic

(** {1 Declaring a name} *)

val declared_twice :
  string -> Source.Span.t -> earlier:Source.Span.t -> Diagnostic.t
(** [declared_twice name span ~earlier] is for a second [name] at [span], when
    the first is at [earlier].

    {v
    type T = int;
    type T = long;

    error: the name `T` is declared multiple times
    v} *)

val never_defined : string -> Source.Span.t -> Diagnostic.t
(** [never_defined name span] is for a function that a `.clm` declares at [span]
    without defining it.

    {v
    int f();

    error: `f` is declared but not defined
    v} *)

val abstract_type_in_module : Source.Span.t -> Diagnostic.t
(** [abstract_type_in_module span] is for the abstract type at [span], which is
    neither in an interface nor in a module type.

    {v
    type T;

    error: abstract type outside of an interface or a module type
    v} *)

val body_in_interface : Source.Span.t -> Diagnostic.t
(** [body_in_interface span] is for the body at [span] of a function in a
    `.clmi`.

    {v
    // main.clmi
    int f() { return 1; }
    // main.clm
    int f() { return 1; }

    error: function defined in an interface
    v} *)

val constexpr_without_body_in_interface : Source.Span.t -> Diagnostic.t
(** [constexpr_without_body_in_interface span] is for the `constexpr` at [span]
    of a function that a `.clmi` only declares.

    {v
    // main.clmi
    constexpr int twice(int n);

    error: `constexpr` function declared without a body in an interface
    v} *)

val body_in_module_type : Source.Span.t -> Diagnostic.t
(** [body_in_module_type span] is for the body at [span] of a function in a
    module type.

    {v
    module type S { int f() { return 1; } }

    error: function defined in a module type
    v} *)

val initializer_in : place:string -> Source.Span.t -> Diagnostic.t
(** [initializer_in ~place span] is for the initializer at [span] of a variable
    in [place], which is `an interface` or `a module type`.

    {v
    module type S { int n = 1; }

    error: variable with an initializer in a module type
    v} *)

val extern_with_body : Source.Span.t -> Diagnostic.t
(** [extern_with_body span] is for the body at [span] of a function that C
    defines.

    {v
    extern int f() { return 1; }

    error: `extern` function with a body
    v} *)

val extern_in_functor : Source.Span.t -> Diagnostic.t
(** [extern_in_functor span] is for the `extern` declaration at [span], in the
    body of a functor.

    {v
    module type Ord { type Key; }
    module cell(elem : Ord) {
        extern int puts(const char* text);
    }

    error: `extern` declaration in a functor
    v} *)

val extern_with_initializer : Source.Span.t -> Diagnostic.t
(** [extern_with_initializer span] is for the initializer at [span] of a
    variable that C defines.

    {v
    extern int n = 1;

    error: `extern` variable with an initializer
    v} *)

val constant_without_value : Source.Span.t -> Diagnostic.t
(** [constant_without_value span] is for a `constexpr` constant at [span] that
    is declared without its value, also in an interface or a module type.

    {v
    module type Config { constexpr int SIZE; }

    error: a constant needs a value
    v} *)

val repeated_specifier : Token.t -> first:Token.t -> Diagnostic.t
(** [repeated_specifier token ~first] is for the storage class specifier [token]
    in a declaration that already has it, at [first].

    {v
    constexpr constexpr int N = 4;

    error: duplicate `constexpr` specifier
    v} *)

val contradicting_specifier : Token.t -> first:Token.t -> Diagnostic.t
(** [contradicting_specifier token ~first] is for the storage class specifier
    [token] in a declaration that has [first] before it, which C23 does not
    allow together.

    {v
    extern constexpr int N = 4;

    error: cannot combine `constexpr` with `extern`
    v}

    {!Storage_classes} has the pairs that are allowed. *)

val auto_beside_type : Token.t -> first:Token.t -> Diagnostic.t
(** [auto_beside_type token ~first] is for the same, where one of the two is an
    `auto` that does not stand for the type, as that is written:

    {v
    constexpr auto int N = 4;

    error: cannot combine `auto` with `constexpr`
    v} *)

(** {1 The interface and its file} *)

(** What has the names that a body has to define: for a file the `.clmi`, and
    the `CellOf` of [module cell(elem : Ord) : CellOf { ... }] or
    [module c : CellOf { ... }]. *)
type declared_by = Interface | Module_type_of_functor | Module_type_of_module

val hides_deprecated : Source.Span.t -> Module_contents.hidden -> Diagnostic.t
(** [hides_deprecated span hidden] is for a module at [span] with a module type
    that does not say that [hidden], which the module has, is deprecated.

    {v
    module type Plain { int next(); }
    module a { [[deprecated]] int next() { return 1; } }
    module plain : Plain = a;

    warning: the module type hides that `next` is deprecated
    v} *)

val already_defined :
  declared_by:declared_by -> string -> Source.Span.t -> Diagnostic.t
(** [already_defined ~declared_by name span] is for [name] at [span], when
    [declared_by] has defined it.

    {v
    // main.clmi
    type T = int;
    // main.clm
    type T = int;

    error: `T` is already defined by the module's interface
    v} *)

val kind_differs :
  declared_by:declared_by ->
  string ->
  Source.Span.t ->
  declared_kind:entity_kind ->
  Diagnostic.t
(** [kind_differs ~declared_by name span ~declared_kind] is for [name] at
    [span], when it is a [declared_kind] in [declared_by].

    {v
    // main.clmi
    int f();
    // main.clm
    type f = int;

    error: `f` is declared as a function in the module's interface
    v} *)

val extern_not_in_interface : string -> Source.Span.t -> Diagnostic.t
(** [extern_not_in_interface name span] is for [name], which is `extern` at
    [span] in the `.clm` and not in the `.clmi`.

    {v
    // main.clmi
    int f();
    // main.clm
    extern int f();

    error: `f` is `extern` here but not in the module's interface
    v} *)

val extern_only_in_interface : string -> Source.Span.t -> Diagnostic.t
(** [extern_only_in_interface name span] is for [name] at [span] in the `.clm`,
    which is `extern` only in the `.clmi`.

    {v
    // main.clmi
    extern int f();
    // main.clm
    int f() { return 1; }

    error: `f` is `extern` in the module's interface but not here
    v} *)

val interface_not_satisfied : string -> entity_kind -> Diagnostic.t
(** [interface_not_satisfied name kind] is for [name], a [kind], which the
    `.clmi` declares and the `.clm` does not mention. It has no place in the
    `.clm`.

    {v
    // main.clmi
    int f();

    error: missing definition of `f`, a function that the module's interface
    declares
    v} *)

val module_not_defined : string -> Diagnostic.t
(** [module_not_defined name] is for the module [name], which the `.clmi`
    declares by its module type and the `.clm` does not mention.

    {v
    // main.clmi
    module type S { int f(); }
    module s : S;

    error: missing definition of `s`, a module that the module's interface
    declares
    v} *)

val functor_not_defined : string -> Diagnostic.t
(** [functor_not_defined name] is for the functor [name], which the `.clmi`
    declares and the `.clm` does not mention.

    {v
    // main.clmi
    module type S { int f(); }
    module same(m : S) : S;

    error: missing definition of `same`, a functor that the module's interface
    declares
    v} *)

val module_declared_here : string -> Source.Span.t -> Diagnostic.t
(** [module_declared_here name span] is for the module [name] at [span] in a
    `.clm`, which does not say what module it is.

    {v
    module s : shape::Sized;

    error: module `s` is declared but not defined
    v} *)

val functor_declared_here : string -> Source.Span.t -> Diagnostic.t
(** [functor_declared_here name span] is for the functor [name] at [span] in a
    `.clm`, which has no body.

    {v
    module twice(m : shape::Sized) : shape::Sized;

    error: functor `twice` is declared but not defined
    v} *)

val functor_body_in_interface : Source.Span.t -> Diagnostic.t
(** [functor_body_in_interface span] is for the body at [span] of a functor in a
    `.clmi`.

    {v
    // main.clmi
    module type S { int f(); }
    module same(m : S) : S { int f() { return m::f(); } }

    error: functor defined in an interface
    v} *)

val module_body_in_interface : string -> Source.Span.t -> Diagnostic.t
(** [module_body_in_interface name span] is for the body at [span] of the module
    [name] in a `.clmi`.

    {v
    // main.clmi
    module counter { int add(int n); }

    error: module defined in an interface
    v} *)

val module_body_in_module_type : string -> Source.Span.t -> Diagnostic.t
(** [module_body_in_module_type name span] is for the body at [span] of the
    module [name] in a module type.

    {v
    module type S {
        module counter { int add(int n); }
    }

    error: module defined in a module type
    v} *)

val functor_body_in_module_type : string -> Source.Span.t -> Diagnostic.t
(** [functor_body_in_module_type name span] is for the body at [span] of the
    functor [name] in a module type.

    {v
    module type S {
        module cell(elem : Any) { int count = 0; }
    }

    error: functor defined in a module type
    v} *)

(** {1 Includes} *)

val module_not_found : module_name -> Source.Span.t -> Diagnostic.t
(** [module_not_found name span] is for the include at [span] of [name], when
    there is no such file.

    {v
    module m = #include "missing";
    module n = #include "<missing>";

    error: cannot find `missing.clmi` or `missing.clm`
    error: cannot find `missing.clmi` or `missing.clm`
      = note: a name in angle brackets is looked for in the `-I` directories
    v} *)

val include_cycle : Symbol.Module_id.t list -> Source.Span.t -> Diagnostic.t
(** [include_cycle ids span] is for the include at [span], which is one of those
    that lead from the first of [ids] to the last, the same module.

    {v
    module me = #include "main";

    error: cycle detected when including a module
    v} *)

val headers_failed : string list -> Source.Span.t -> Diagnostic.t
(** [headers_failed errors span] is for the C headers that are included at
    [span]. The [errors] are what clang says, each in a note. Here `bad.h` has
    `int x` with no semicolon.

    {v
    // main.clm
    module c = #include "bad.h";

    error: failed to read C headers
    v} *)

val source_extension : string -> Source.Span.t -> Diagnostic.t
(** [source_extension extension span] is for the include at [span], whose name
    ends in [extension].

    {v
    module m = #include "shape.clm";

    error: unexpected extension in the name of a module
    v} *)

val several_modules : Source.Span.t -> Diagnostic.t
(** [several_modules span] is for the include at [span] with more than one name,
    not all of them C headers.

    {v
    module m = #include("shape", "other");

    error: cannot include several modules at once
    v} *)

val malformed_include : Source.Span.t -> Diagnostic.t
(** [malformed_include span] is for the include at [span] of something that is
    not a plain string.

    {v
    module m = #include(1);

    error: invalid argument to `#include`
    v} *)

(** {1 Names that are not found}

    Each has the [name] that is not found and its [span]. For one with a
    [module_name], the path before the name leads to that module. *)

val not_declared : string -> Source.Span.t -> Diagnostic.t
(** [not_declared name span] is for a name that stands alone.

    {v
    type T = missing;

    error: cannot find `missing` in this scope
    v} *)

val not_in_module :
  string -> Source.Span.t -> module_name:string -> Diagnostic.t
(** [not_in_module name span ~module_name] is for the last name of a path.

    {v
    type T = shape::missing;

    error: cannot find `missing` in module `shape`
    v} *)

val unusable : unusable -> Source.Span.t -> Diagnostic.t
(** [unusable reason span] is for a use at [span] of a name that a C header
    declares and that no program can use, for that [reason].

    {v
    // old.h
    __attribute__((unavailable("use `next`"))) int before(int n);

    old::before(1)

    error: cannot use `before`, which its C header marks as `unavailable`
      = note: the header says: use `next`
    v}

    The name is in the message, as [span] can be the argument of a functor that
    needs it. *)

val no_module : string -> Source.Span.t -> Diagnostic.t
(** [no_module name span] is for the first name of a path, or an alias.

    {v
    type T = missing::Point;

    error: cannot find module `missing` in this scope
    v} *)

val no_module_in : string -> Source.Span.t -> module_name:string -> Diagnostic.t
(** [no_module_in name span ~module_name] is for a name in the middle of a path.

    {v
    type T = shape::missing::Point;

    error: cannot find module `missing` in module `shape`
    v} *)

val no_module_type : string -> Source.Span.t -> Diagnostic.t
(** [no_module_type name span] is for a module type that stands alone.

    {v
    module type S = missing;

    error: cannot find module type `missing` in this scope
    v} *)

val no_module_type_in :
  string -> Source.Span.t -> module_name:string -> Diagnostic.t
(** [no_module_type_in name span ~module_name] is for a module type at the end
    of a path.

    {v
    module type S = shape::missing;

    error: cannot find module type `missing` in module `shape`
    v} *)

val no_type_to_define : string -> Source.Span.t -> Diagnostic.t
(** [no_type_to_define name span] is for a type that is given to a module type
    which has none of that name.

    {v
    module type S = shape::Sized<U = int>;

    error: cannot find type `U` in this module type
    v} *)

val no_tag :
  Ast.tag_kind ->
  string ->
  Source.Span.t ->
  module_name:string ->
  is_name:bool ->
  Diagnostic.t
(** [no_tag kind name span ~module_name ~is_name] is for the tag [name] of a C
    header, written with the keyword of [kind]. [is_name] is whether the header
    has something else with that name, as a typedef. A help then says to leave
    out the keyword.

    {v
    type T = struct geo::missing;

    error: cannot find `struct missing` in module `geo`
    v} *)

(** {1 Names that are found and cannot be used} *)

val used_before_defined :
  string -> Source.Span.t -> of_:string -> defined:Source.Span.t -> Diagnostic.t
(** [used_before_defined name span ~of_ ~defined] is for the module or module
    type [name] at [span], in a path that sees only what is above it. The file
    has [defined] the module [of_] further down. That is [name] itself, what
    [name] is an alias of in the interface, or a module that [name] is in. The
    path of an argument can also lead there through another file, as
    `users::lib::s` in `lib.clm`, whose `.clmi` declares `s`.

    {v
    lib.clmi    module s : Shape;
                module again = s;
    lib.clm     module t = again;
                module v = vec;
                module s = #include "shape";
                module vec = #include "vec";

    error: `again` is used before `s` is defined
    error: `vec` is used before it is defined
    v} *)

val ambiguous : string -> Source.Span.t -> string -> string -> Diagnostic.t
(** [ambiguous name span a b] is for [name] at [span], which the opened modules
    with the paths [a] and [b] both have. Here both `a` and `b` declare a
    `Point`.

    {v
    // main.clm
    module a = #include "shape";
    module b = #include "other";
    using module a;
    using module b;
    type T = Point;

    error: `Point` is ambiguous
    v} *)

val defined_as_itself : string -> Source.Span.t -> Diagnostic.t
(** [defined_as_itself name span] is for the module [name], which the `.clmi`
    declares and the `.clm` defines at [span] as what it is itself. For one that
    is declared inside another, [name] is its path, `t::inner`. With `module lib
    = #include "lib";` in `a.clm`:

    {v
    // lib.clmi
    module s : { int f(); };

    // lib.clm
    module a = #include "a";
    module s = a::lib::s;

    error: module `s` is defined as itself
    v} *)

val functor_defined_as_itself : string -> Source.Span.t -> Diagnostic.t
(** [functor_defined_as_itself name span] is for the functor [name], which the
    `.clmi` declares and the `.clm` defines at [span] as what it is itself. With
    `module lib = #include "lib";` in `a.clm`:

    {v
    // lib.clmi
    module type Any { type Key; }
    module f(elem : Any) : Any<Key = elem::Key>;

    // lib.clm
    module a = #include "a";
    module f = a::lib::f;

    error: functor `f` is defined as itself
    v} *)

val functor_not_applied : string -> Source.Span.t -> Diagnostic.t
(** [functor_not_applied name span] is for the functor [name] at [span], where a
    module is needed.

    {v
    module twice(m : shape::Sized) { int two = 2; }
    int n = twice::two;

    error: expected a module, found the functor `twice`
    v} *)

val unusable_macro : string -> unusable_macro -> Source.Span.t -> Diagnostic.t
(** [unusable_macro name reason span] is for the macro [name] of a C header at
    [span], which was not imported for the [reason].

    {v
    int n = geo::TWICE;

    error: cannot use `TWICE`, a macro with parameters
    v}

    {v
    int n = geo::OPEN;

    error: cannot use `OPEN`, a macro that does not expand to a usable
    expression
    v} *)

val tag_kind_differs :
  string ->
  Source.Span.t ->
  written:Ast.tag_kind ->
  declared:Ast.tag_kind ->
  Diagnostic.t
(** [tag_kind_differs name span ~written ~declared] is for the tag [name] at
    [span], with the keyword of [written] where the header has the one of
    [declared].

    {v
    type T = union geo::point;

    error: `point` is declared with `struct` in its header
    v} *)

val tag_in_using :
  string -> Source.Span.t -> module_name:string -> Ast.tag_kind -> Diagnostic.t
(** [tag_in_using name span ~module_name kind] is for a `using` of [name] at
    [span], which is only a tag of [kind] in the C header.

    {v
    using geo::only;

    error: cannot bring a tag into scope with `using`
    v} *)

(** {1 A module and its module type}

    Each is at the [span] of the module that the module type is given to, and
    names what is in it. *)

val not_all_declared :
  asked_by:asked_by -> string list -> Source.Span.t -> Diagnostic.t
(** [not_all_declared ~asked_by names span] is for a module without the [names]
    that its module type asks for, or for a functor that does not make them. It
    is also for the module type of a definition, if that lacks what the `.clmi`
    declares. The label lists them.

    {v
    module type S {
        int area(shape::Point p);
        int width();
    }
    module s : S = shape;

    error: module does not have everything that its module type declares
    v} *)

val kind_not_as_asked :
  asked_by:asked_by ->
  string ->
  Source.Span.t ->
  wanted:entity_kind ->
  found:entity_kind ->
  Diagnostic.t
(** [kind_not_as_asked ~asked_by name span ~wanted ~found] is for [name], a
    [wanted] in the module type and a [found] in the module.

    {v
    module type S { type area; }
    module s : S = shape;

    error: `area` is a type in the module type
    v} *)

val module_not_the_same :
  asked_by:asked_by -> string -> Source.Span.t -> Diagnostic.t
(** [module_not_the_same ~asked_by name span] is for the module [name] inside
    the module, when the module type says with `=` which one it is. Here `other`
    has an `inner` that is not `shape`.

    {v
    module type S { module inner = shape; }
    module s : S = other;

    error: module `inner` is not the one in the module type
    v} *)

val functor_not_the_same :
  asked_by:asked_by -> string -> Source.Span.t -> Diagnostic.t
(** [functor_not_the_same ~asked_by name span] is for a functor [name] that the
    module type gives another name to, where the module at [span] has another
    functor.

    {v
    module type Sets { module sorted(elem : Ord) : SetOf; module pick = sorted; }
    module s : Sets = coll;                    `coll::pick` is `coll::hashed`

    error: functor `pick` is not the one in the module type
    v} *)

val alias_is_own_in_parameter :
  asked_by:asked_by -> string -> Source.Span.t -> Diagnostic.t
(** [alias_is_own_in_parameter ~asked_by name span] is {!module_not_the_same}
    with a note, for a module [name] of a functor parameter. Here `elem::again`
    has the types of `elem::order`, and is another module.

    {v
    module type Holds { module order : Any; module again = order; }
    module keep(elem : Holds) { module s : Holds = elem; }

    error: module `again` is not the one in the module type
    note: in a functor parameter, an alias in the module type is a module of
    its own
    v} *)

(** How a module type in a module differs from the one of its name in the module
    type that the module is given. *)
type difference =
  | Not_in_module of string  (** only the module type has it *)
  | Only_in_module of string
  | Kind of { name : string; wanted : entity_kind; found : entity_kind }
      (** such as a function in the one and a type in the other *)
  | Abstract_in_one of string  (** a type that only one of them defines *)
  | Another_module of string
  | Number_of_parameters of { name : string; wanted : int; found : int }
      (** of a functor that both declare *)

val inside_module_type : string -> difference -> difference
(** [inside_module_type outer difference] is [difference], which is in the
    module type [outer], with its name as it is seen from outside of that:
    `Inner::f` for the `f` of `Inner`. *)

val seen_from_the_other : difference -> difference
(** [seen_from_the_other difference] is the same difference where the two module
    types change places: `f` is only in the one, and so not in the other. *)

val module_type_not_the_same :
  asked_by:asked_by -> string -> difference -> Source.Span.t -> Diagnostic.t
(** [module_type_not_the_same ~asked_by name difference span] is for the module
    type [name] inside the module. A note says what the [difference] is.

    {v
    module type S { module type Sized { int f(); } }
    module s : S = shape;

    error: module type `Sized` is not the one in the module type
    v} *)

(** {1 A functor that is only declared}

    The examples have this interface:

    {v
    // main.clmi
    module type Ord { type Key; int compare(Key a, Key b); }
    module type MaxOf { type Key; Key max(Key a, Key b); }
    module max(elem : Ord) : MaxOf<Key = elem::Key>;
    v}

    For a functor of a module type they say "the module type" and not "the
    interface". *)

val wrong_number_of_parameters :
  declared_in:asked_by ->
  string ->
  Source.Span.t ->
  declared:int ->
  found:int ->
  Diagnostic.t
(** [wrong_number_of_parameters ~declared_in name span ~declared ~found] is for
    the functor [name], which is defined at [span] with [found] parameters.

    {v
    module max(elem : Ord, other : Ord) { }

    error: functor `max` has 2 parameters but its declaration in the interface
    has 1
    v} *)

val parameter_asks_for_more :
  declared_in:asked_by -> string -> difference -> Source.Span.t -> Diagnostic.t
(** [parameter_asks_for_more ~declared_in name difference span] is for the
    parameter [name] of a functor, whose module type has something that the one
    which is declared for it has not. The functor is defined at [span]. In the
    [difference], what is wanted is what [name] asks for.

    {v
    module max(elem : { type Key; int hash(Key a); }) { }

    error: parameter `elem` asks for something that the interface does not
    declare
    v} *)

val module_not_functor : string -> Source.Span.t -> Diagnostic.t
(** [module_not_functor name span] is for the [name] of a module that is given a
    module type at [span], where it is a functor.

    {v
    module type Collections { module sorted(elem : Ord) : SetOf; }
    module c : Collections = coll;                  `coll::sorted` is a module

    error: expected a functor, found the module `sorted`
    v} *)

val defined_as_module : string -> Source.Span.t -> Diagnostic.t
(** [defined_as_module name span] is for the [name] at [span], a functor in the
    interface that the `.clm` defines as a module.

    {v
    module max = shape;

    error: expected a functor, found the module `max`
    v} *)

(** {1 Applying a functor} *)

val applied_to_module : string -> Source.Span.t -> Diagnostic.t
(** [applied_to_module name span] is for the path of a module where a functor is
    applied.

    {v
    module shape = #include "shape";
    module a = shape(int_ord);

    error: expected a functor, found the module `shape`
    v} *)

val wrong_number_of_arguments :
  string -> Source.Span.t -> wanted:int -> found:int -> Diagnostic.t
(** [wrong_number_of_arguments name span ~wanted ~found] is for an application
    of the functor [name] to [found] arguments.

    {v
    module cell(elem : Ord) { }
    module a = cell(int_ord, int_ord);

    error: functor `cell` takes 1 argument but 2 arguments were supplied
    v} *)

val applied_in : place:string -> name:string -> Source.Span.t -> Diagnostic.t
(** [applied_in ~place ~name span] is for an application in [place], an
    interface or a module type, which would be bound to [name]. These only
    declare things, and the module that a functor makes has code.

    {v
    // lib.clmi
    module a = coll::cell(int_ord);

    error: functor application in an interface
        = help: declare the module by its module type, `module a : S;`, and
          apply the functor where it is defined
    v} *)

val alias_of_parameter :
  name:string ->
  parameter:string ->
  types:string list ->
  type_inside:string option ->
  Source.Span.t ->
  Diagnostic.t
(** [alias_of_parameter ~name ~parameter ~types ~type_inside span] is for a
    [name] in a module type that is bound to [parameter], the path of a
    parameter of a functor or of a module in one, whose module type has the
    [types].

    {v
    module cell(elem : Ord) {
        module type Ordered { module order = elem; }
    }

    error: cannot alias a functor parameter in a module type
        = help: write `module order : S<Key = elem::Key>;`, where `S` is the
          module type of `elem`
    v}

    `S<...>` can't give a type that is in a module of [parameter]. If there is
    one, [type_inside] is its path from there, as `deep::T`, and the help says
    to write a module type with it. *)
