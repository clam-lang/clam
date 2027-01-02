module Types = struct
  (** Which name the linker knows a function or a variable by. *)
  type linkage =
    | Native
        (** `int area(Point p);` in Clam. The C backend makes a name with the
            module in it. *)
    | C_symbol  (** declared `extern`: the symbol is the name itself *)
    | C_header of C_include.entity
        (** what a C header declares, or a macro in it *)

  (** A name with a value that is known when the program is compiled: an
      enumerator, a `constexpr` constant, or a macro of a C header. It is what
      the name means to other modules, and its type follows from its value
      ([Value.constant_type]):

      {v
      type Colour = enum { RED, GREEN };   GREEN: Enumerator { Colour, 1 }
      constexpr long LIMIT = 64;           LIMIT: Integer_constant { long, 64 }
      constexpr Colour LAST = GREEN;       LAST: Enum_constant { Colour, 1 }
      v}

      It is kept apart from [Typed.constant], which can also be an address or an
      aggregate: a `constexpr` of a pointer or a struct would need an object in
      the C, which is not implemented. An [Enumerator] and an [Enum_constant]
      keep their enum, where a [Typed.Int_value] has only the integer type. The
      two differ in how [Matching] compares them: an enumerator is a part of its
      enum and is compared with it, and an [Enum_constant] is compared by its
      value, as the other constants are. [constant_of_value] in
      [Constant_expression] makes one from the value of a `constexpr`
      initializer, and [Expression.locate_name] in `Check` puts it in place of
      each use, as a literal. *)
  type constant =
    | Integer_constant of Integer.typed_value
        (** `#define LIMIT 3`, or `constexpr int LIMIT = 3;` *)
    | Floating_constant of {
        ty : Floating.t;
        value : Floating.value;
        origin : floating_origin;
      }  (** `#define SCALE 2.5`, or `constexpr double SCALE = 2.5;` *)
    | Bool_constant of bool  (** `constexpr bool VERBOSE = true;` *)
    | Enumerator of { enum : Ty.enum; value : Z.t }
        (** `B` in [type E = enum { A, B };], with the value 1 *)
    | Enum_constant of { enum : Ty.enum; value : Z.t }
        (** `FIRST` after `constexpr E FIRST = A;`, with the value 0 *)
    | C_string of { element : Integer.t; units : int iarray }
        (** `#define NAME "ab"`: a string as [c"..."], with no zero at the end
            of [units] *)
    | Null  (** a null pointer, as `NULL` *)

  (** Who gives a floating constant its value, which decides where a constant
      can use it. In the length of an array `(int)HALF` is an error for a
      [Clam_constant], as in clang. C23 allows it. A [C_macro] counts as its
      value there. *)
  and floating_origin =
    | Clam_constant  (** `constexpr double HALF = 0.5;` *)
    | C_macro of usable  (** `#define HALF 0.5` *)

  (** Where the value of a floating macro can be used. *)
  and usable = Symbol.C_key.usable = Everywhere | Not_in_constant

  (** What evaluating a C expression gives: a place that can be assigned to, as
      `errno`, or only a value, as `(counter + 1)`. *)
  type gives = Place | Value

  (** Whether a function can be called where a constant is needed, and then run
      at compile time. *)
  type constexpr =
    | Constexpr  (** [constexpr int twice(int n) { return n * 2; }] *)
    | Not_constexpr  (** any other function, and every function of C *)

  (** Who declares the parameters of a function, which decides whether the
      declarations of the function must agree on more than their types. *)
  type params =
    | Declared_in_clam of string option list
        (** the names of the parameters in the first declaration of the
            function, which a caller sees besides their types. In
            [int scale(int* restrict out, int);] they are [[Some "out"; None]].
            Every declaration of the function must write the same
            ([Function_declarations.disagreements]). *)
    | Declared_in_c
        (** by a C header, where C's rules hold: the names of the parameters do
            not count *)

  (** Whether a call of a function comes back, as its first declaration says. *)
  type returns =
    | Returns
    | Never_returns
        (** `[[noreturn]] void stop();`, and `exit` of `<stdlib.h>`. What
            follows a call is not reachable. *)

  type function_ = {
    signature : Ty.signature;
    constexpr : constexpr;
    params : params;
    returns : returns;
    nodiscard : Attributes.mark option;
        (** `[[nodiscard]] int next();`, on its first declaration. It is [None]
            also if only the type of the result has the attribute, which is in
            {!Nodiscard_types}. *)
  }

  (** What a name that is not a type is. *)
  type kind =
    | Function of function_
    | Variable of Ty.slot
    | Constant of constant
    | Expression of { slot : Ty.slot; gives : gives }
        (** a macro of a C header that is not a constant, as `NEXT` after
            `#define NEXT (counter + 1)`. It is evaluated at each use, as by a
            function that returns the value or a pointer to the place. *)

  type value = { kind : kind; linkage : linkage }

  (** What a name in a constant expression stands for, as far as a constant
      needs to know. *)
  type name_in_constant =
    | Has_value of constant
        (** `LIMIT` after `constexpr int LIMIT = 64;`, an enumerator, or a macro
            of a C header *)
    | Not_constant
        (** a variable, as `n` in `int[n]`, or a macro of a C header that is not
            a constant or is [Not_in_constant] *)
    | Function_name of function_
        (** `twice` in `twice(2)`, which a constant can call if it is
            `constexpr` *)
    | Type_name  (** `Colour` in `(Colour)1` *)
    | Reported  (** what is wrong with it has been reported *)

  type names_in_constant = Ast.path -> name_in_constant
  (** A function that says what each path in a constant expression stands for.
      It finds a constant that is not evaluated yet, and evaluates it first, so
      that a constant can name another below it. In the same way it reads the
      declarations of a function:

      {v
      constexpr int HALF = LIMIT / 2;   asks for LIMIT, which is evaluated now
      constexpr int LIMIT = 64;
      v}

      A constant or the type of a function that needs itself is reported, and is
      [Reported]. *)

  (** What the initializer of a `constexpr` constant gives. *)
  type evaluation =
    | Evaluates_to of constant
    | Evaluation_reported  (** it has no value, which the diagnostics say *)
    | Needs_function_being_checked
        (** It calls a function whose body is being checked, and which names the
            constant. That is a cycle, which is left to who knows the name of
            the constant:

            {v
            constexpr int size() { return sizeof(int[N]); }
            constexpr int N = size();
            v} *)

  type evaluated_constant = {
    found : evaluation;
    diagnostics : Source.Diagnostic.t list;
  }

  type eval_const =
    Modules.t ->
    named:names_in_constant ->
    name:Source.Span.t ->
    declared:Ty.slot ->
    Ast.expr ->
    evaluated_constant
  (** A function that evaluates the initializer of a `constexpr` constant.
      [eval_const scope ~named ~name ~declared e] is the value of [e], as the
      type [declared] of the constant at [name], and what there is to report
      about it. [scope] has the names that [e] can have in it: those of the
      module or the module type that declares the constant. [named] says what
      they are.

      See {!checks}. *)

  type constant_in_type =
    Modules.t -> named:names_in_constant -> Elaborate.constant
  (** A function that evaluates a constant expression in a type, as the length
      of an array. [constant scope ~named] is the [Elaborate.constant] for the
      types that are written where [scope] has the names, as [eval_const] is for
      an initializer.

      See {!checks}. *)

  type names = {
    type_of : Ty.slot Symbol.Map.t;
    symbol_of : Symbol.t Symbol.Map.t;  (** of functions and variables *)
    body_of : Symbol.Body_id.t Symbol.Body_id.Map.t;
  }
  (** What the names and bodies of the modules that are given a module type are
      in the modules that they are made from. For

      {v
      // ints.clmi
      type Item = int;
      type Pair = struct { int a; };
      Item* first();

      // main.clm
      module ints = #include "ints";
      module type List {
          type Item;
          type Pair = struct { int a; };
          Item* first();
      }
      module m : List = ints;
      v}

      that of `main` has

      {v
      type_of      m::Item    ->   int
      symbol_of    m::first   ->   ints::first
      body_of      m::Pair    ->   ints::Pair      the structs, by their bodies
      v}

      The module on the right can be one like `m` too, and then it has entries
      of its own. So has a module in the body of a functor:

      {v
      module cell(elem : Ord) {
          module order : Ord = elem;
      }

      symbol_of    order::compare   ->   elem::compare
      v} *)

  type application = {
    instance_id : Symbol.Instance_id.t;  (** the module that it makes, `a` *)
    application_id : Symbol.Application.t;
    owner : Symbol.Owner.t;  (** of what it declares: [Module [ "a" ]] *)
    at : Source.Span.t;  (** the whole of `cell(int_ord)` *)
    applied_by : Symbol.Application.user option;
        (** the functor that it is a part of, or [None] at the top of a file *)
    functor_in : Symbol.Instance_id.t option;
        (** the module that the functor is in, if an application makes that: `a`
            for `a::inner(int_ord)` *)
    arguments : names;  (** what each name of a parameter is in the argument *)
    argument_of : Symbol.Application.argument Symbol.Instance_id.Map.t;
        (** the argument for a parameter, and what each module in the parameter
            is in the argument *)
    made : Symbol.t Symbol.Map.t;
        (** the function or variable of `a` for each that the functor shows *)
    abstract_types : Symbol.t list;
        (** the types that the functor shows with no definition, as `Cell` for
            `module cell(elem : Ord) : CellOf`, if `CellOf` has `type Cell;` *)
    functors : given_functor Symbol.Application.Functor_map.t;
        (** what each functor of a parameter is in the argument *)
  }

  and given_functor = {
    makes : names;
        (** what each name that the functor of the parameter declares is in what
            [application] makes *)
    application : application;
  }
  (** An application of a functor. After `module a = cell(int_ord);`, where the
      functor is

      {v
      module cell(elem : Ord) {
          int checks = 0;
          bool same(elem::Key x, elem::Key y) {
              checks++;
              return elem::compare(x, y) == 0;
          }
      }
      v}

      it has

      {v
      arguments    type_of      elem::Key       ->   int
                   symbol_of    elem::compare   ->   int_ord::compare
      made                      checks          ->   a::checks
                                same            ->   a::same
      v}

      The types that it makes are those of the functor with [application_id]
      ([Symbol.apply]), so they need no entries.

      A functor in a parameter is given as if it was defined as the one of the
      argument. With

      {v
      module type Collections { module sorted(elem : Ord) : SetOf; }
      module use(c : Collections) { module ints = c::sorted(int_ord); }
      module u = use(coll);
      v}

      the [application] for `c::sorted` is `coll::sorted(elem)`, and [makes]
      says that the `Set` of `SetOf` is the one of `coll::sorted(elem)`. Both
      are in terms of the parameters, `elem` and `c`. *)

  type realized = {
    names : names;
    functors : given_functor Symbol.Application.Functor_map.t;
        (** For a functor that the `.clmi` declares and the `.clm` defines: what
            each functor in a parameter of the definition is in the parameter
            that the `.clmi` has. *)
    argument_of : Symbol.Application.argument option Symbol.Instance_id.Map.t;
        (** what a module that a `.clmi` only declares is as the argument of a
            functor. After `module s : Ord;` in `lib.clmi`, whoever includes
            `lib` has [None] for `s`. `lib.clm` has `module s = int_ord;`, and
            so [int_ord]. *)
    applications : application Symbol.Instance_id.Map.t;
        (** by their [instance_id] *)
    declare_functors : Symbol.Module_id.Set.t;
        (** the modules whose `.clmi` declares a functor without its body, which
            only their `.clm` has *)
  }
  (** What the modules that have a module type, and those that functors make,
      are in the program. `Check` does not look at it, as `m::Item` above is not
      known to be an `int`. It is for `Lower.realized`, and so for `Mono`. *)

  type t = {
    values : value Symbol.Map.t;  (** the functions, variables and constants *)
    types : Ty.slot Symbol.Map.t;  (** what each named type stands for *)
    structs : Ty.structs;
    enums : Ty.enums;
    nodiscard : Nodiscard_types.t;
    deprecated_members : Deprecated_members.t;
    realized : realized;  (** for `Mono` *)
  }
  (** What the names at a module's top level are, by symbol, with the members of
      the structs in them and the enumerators of the enums. For

      {v
      type Point = struct { int x; int y; };
      type Pixel = Point;
      int area(Pixel corner);
      v}

      it has this:

      {v
      types      Point -> Struct id
                 Pixel -> Struct id, the same one
      values     area  -> Function int(Struct id), Native
      structs    id    -> x: int, y: int
      enums
      v} *)

  type declarations = {
    value : Symbol.t -> used_at:Source.Span.t -> value option;
        (** a function, a variable or a constant, or [None] for anything else,
            and for what was reported *)
    is_type : Symbol.t -> bool;
        (** whether it is a named type, which nothing has to be read for *)
    type_ : Symbol.t -> used_at:Source.Span.t -> Ty.slot option;
        (** what a named type stands for, or [None] for what is not one *)
    real_value : Symbol.t -> Symbol.t option;
        (** what a function or a variable stands for, as far as the files show.
            After `module own : Counts = h;` it gives `h::counter` for
            `own::counter`, and so it does for the `counter` of a module that a
            functor makes from `h`. A name of a parameter stands for itself, and
            so does one of a module that a `.clmi` only declares. It is [None]
            for `own::counter` while the file is read, before its modules are
            compared with their module types. *)
    aligned_typedef : Ty.slot -> string option;
        (** the name of a typedef of a C header for the type of a place with the
            alignment of that place, as in {!Aligned_typedefs.find}, for a
            message *)
    real : (used_at:Source.Span.t -> Ty.substitution) option;
        (** what this file puts for the types that its own `.clmi` leaves
            abstract, and [None] if it has no `.clmi`. Another file that
            includes the `.clmi` has a `lib::Key*`, which is an `int*` in
            `lib.clm` after `type Key = int;`. What is wrong with a type is
            reported at [used_at], and it is an [Error] then. *)
  }
  (** What `Check` asks of the names that are not of a function. They are
      functions, and not the maps of {!t}, as a `constexpr` function can be
      checked while the file is read, and what it names is read then. [used_at]
      is where the name is used, for what is wrong with that. *)

  type on_demand = { declarations : declarations; bodies : Elaborate.bodies }
  (** What is known of a file while it is read: its names, and the members of
      its structs. *)

  type 'functions checks = {
    constant : constant_in_type;
    eval_const : eval_const;
    functions : unit -> 'functions * Source.Diagnostic.t list;
        (** checks the `constexpr` functions that no constant has called, and
            gives all of them, with what there is to report about any *)
  }
  (** What {!S.read} needs of `Check`, which depends on this library and so has
      to hand it in ([Check.constexpr]). Both kinds of constants can call the
      `constexpr` functions of the file, which are checked then. *)

  type file = {
    own : t;  (** what the file declares, and nothing of other modules *)
    included : t;
        (** what the modules that it includes declare, with the file's own
            definitions in it *)
    applications : application list;
        (** those at the top of the file, in order. The ones in the bodies of
            functors are only in {!realized}. *)
    real : Ty.substitution option;
        (** what the file puts for the types that its own `.clmi` leaves
            abstract, or [None] if it has no `.clmi` *)
    externs : (Symbol.t * Source.Span.t) list;
        (** the names that the file itself declares `extern`, and where. Those
            in a module type are left out, as they declare nothing of C's. *)
    noted : Named.name list Lazy.t;
        (** the names that this finds outside of functions, for an editor: the
            name of each member of a body that the file writes, where it
            declares the member, and the names of each path that it looks up, in
            the types and the constants. For
            [type Point = struct { int x; int y; };] the `x` at 26..27 declares
            the member 0 of the body at 13, and in [int area(shape::Point* p);]
            `shape` uses the module and `Point` the type. A compile keeps a cons
            for each, and nothing reads it. The names are made when it is
            forced. *)
  }
  (** What {!S.read} finds. *)
end

(** The types of what a module declares, which is all that another module can
    know of it.

    `Modules` finds which names there are and gives each a symbol. This finds
    what each symbol is: the type of a function or a variable, what a `type`
    stands for, and what is in a struct. `Check` then checks the function bodies
    against it.

    {v
    shape.clmi          Modules           Interface
    -----------------   ---------------   -------------------------------
    type Point = ...    Point#0, a type   Point#0 is Struct id
    int area(Point);    area#1, a         area#1 is int(Struct id)
                        function
    v}

    A file is read by [read], with nothing of the other files but their [t]. *)
module type S = sig
  include module type of struct
    include Types
  end

  module Elaborate = Elaborate
  module Annotation = Annotation
  module Nodiscard_types = Nodiscard_types
  module Deprecated_members = Deprecated_members
  module Static_of_header = Static_of_header

  val empty : t
  (** Has nothing in it. *)

  val prelude : Target.t -> t
  (** [prelude target] has the types that every module has without an include,
      such as `size_t`, as they are on [target]. *)

  val c_string : Integer.t -> Ty.t
  (** [c_string element] is the type of [c"..."], `const char*`, where [element]
      is the type of `char` on the target. *)

  val static : value -> C_include.static option
  (** [static value] is what a use of [value] leads to that each C file has its
      own of, so that no other C file can use it ({!Static_of_header}): a
      `static` variable of a C header that can change, or a `static` function
      that is not `inline`. After [static int counter;] it is `counter` for the
      variable, and for a macro `NEXT` that is `(counter + 1)`. *)

  val only_called : value -> string option
  (** [only_called value] is the C type of a function of a C header that can be
      called and not be used as a value, as no type of Clam has what is in it:
      `int (int) __attribute__((ms_abi))`. It is [None] for everything else. *)

  val in_constant : value -> name_in_constant
  (** [in_constant value] is what a name of [value] is in a constant expression:
      [Has_value] for a constant, [Function_name] for a function, and
      [Not_constant] for a variable or a macro that is not a constant. *)

  val enumerator_being_read :
    (unit -> Integer.typed_value option) -> name_in_constant
  (** [enumerator_being_read value] is what an enumerator whose body is being
      read is in a constant expression, where [value] is what
      [Elaborate.Being_read] gives for it. Until the body ends it is an integer:
      `A` in [enum { A = 1, B = A * 2 }]. It is [Reported] if the value needs
      itself. *)

  val evaluating : Ty.slot -> gives -> Ty.signature
  (** [evaluating slot gives] is the type of the function that stands for an
      [Expression]. It has no parameters, and returns the value, or for a
      [Place] a pointer to it. With an `int` in [slot]:

      {v
      #define NEXT (counter + 1)     Value     int()
      errno                          Place     int*()
      v}

      So `Check` and `Lower` treat a use of the macro as a call. *)

  val declarations : real:Ty.substitution option -> t -> declarations
  (** [declarations ~real t] answers from what is in [t], all of which is known,
      and [real] is what {!S.read} found for a file with a `.clmi`. Its
      [real_value] has a table that it makes once, so keep it for all the names
      of a file. *)

  val union : t -> t -> t
  (** [union a b] has what is in [a] and what is in [b]. They are of different
      modules, or of a module and its own interface. Where both have a symbol,
      that of [a] counts. *)

  val read :
    Target.t ->
    loaded:Modules.Loaded.t ->
    Modules.t ->
    Symbol.Body_id.origin ->
    interface:t option ->
    included:t ->
    checks:(on_demand -> 'functions checks) ->
    Ast.file ->
    (file * 'functions) * Source.Diagnostic.t list
  (** [read target ~loaded module_ origin ~interface ~included ~checks file] is
      the types of what [file] declares and includes, its checked `constexpr`
      functions, and what there is to report.

      - [module_] is the module as `Modules` read it from the same [file], and
        [loaded] has the files that it reaches.
      - [origin] says whether [file] is the `.clmi` or the `.clm`.
      - [interface] is what the module's own `.clmi` gave, or [None] if it has
        none, or if [file] is the `.clmi`.
      - [included] is what the modules that [file] includes gave. It can have
        more modules in it: the time does not depend much on how many there are,
        but for a [file] with an [interface], which goes through them all.
      - [checks known] evaluates the constants in types, and the value of each
        `constexpr` constant that [file] declares, and checks the functions that
        these call. [known] is what is known of [file] at each moment. What a
        name stands for is found on demand: a constant is evaluated, and the
        type whose body declares an enumerator or the declarations of a function
        are read, when one is needed. So the order of the declarations does not
        matter:

      {v
      int[(int)LARGE] table = {};                 int[4]
      type Size = enum { SMALL = 1, LARGE = SMALL * N };
      constexpr int N = 4;
      v}

      A value that needs itself is reported:

      {v
      constexpr int A = B + 1;
      constexpr int B = A;

      error: cycle detected when evaluating `A`
      v}

      What is in [interface] is a part of the result, with the types that it
      leaves abstract defined:

      {v
      stack.clmi    type Stack;                     types: Stack -> Abstract
                    int depth(Stack* stack);        depth: int(Abstract* stack)

      stack.clm     type Stack = struct {           types: Stack -> Struct id
                        int depth;                  depth: int(Struct id* stack)
                    };
                    int depth(Stack* stack) {
                        return stack.depth;
                    }
      v}

      The file must agree with [interface]. If `depth` returned a `bool` in
      `stack.clm`, this would report

      {v error: `depth` redeclared with a different type v}

      A module that [file] includes can include the interface of [file]. What it
      has of an abstract type is then replaced too:

      {v
      log.clmi      module stack = #include "stack";
                    void print(stack::Stack* stack);     void(Abstract* stack)

      stack.clm     module log = #include "log";
                    log::print(stack);                   void(Struct id* stack)
      v} *)

  val not_a_type : Source.Span.t -> Source.Diagnostic.t
  (** [not_a_type span] is the error for a name that is not of a type, where a
      type is written, as `area*` for a function `area`. *)

  val defined_as_itself : Source.Span.t -> Source.Diagnostic.t
  (** [defined_as_itself span] is the error for `type T = T*;`, at the `T` on
      the right. *)

  val leads_back_to_itself : Symbol.t -> Source.Span.t -> Source.Diagnostic.t
  (** [leads_back_to_itself symbol span] is the error for a module that makes
      one of its types stand for itself. It is for `module s = shape;`, at
      `shape`, where [symbol] is `s::Q` and `shape.clm` has `type Q =
      lib::s::Q*;`. *)
end
