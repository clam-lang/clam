module Types = struct
  (** What a name is. A [Constant] is an enumerator, or a macro of a C header
      with a value. *)
  type entity_kind = Function | Variable | Type | Constant

  (** Whether a definition is still owed for what is declared:

      {v
      shape.clmi    int area(Point p);         Needs_definition
                    extern int putchar(int c); Complete: C has it
                    type Canvas;               Needs_definition
                    type Point = int[2];       Complete
      shape.clm     int area(Point p) {
                        return p[0] * p[1];
                    }                          area is Complete now
                    type Canvas = int*;        Canvas is Complete now
      v}

      What is owed at the end of the `.clm` is an error. *)
  type completeness = Complete | Needs_definition

  type entity = {
    symbol : Symbol.t;
    kind : entity_kind;
    completeness : completeness;
  }
  (** A function, a variable, a type or a constant that a module declares. *)

  (** What a name stands for. *)
  type 'a entry =
    | Known of 'a
    | Unknown
        (** It is declared, but by something that has been reported, as `m` in
            `module m = #include "missing";`. A use of it is not an error of its
            own. *)
    | Not_implemented of string
        (** declared by a C header with something that is not implemented, named
            as [Diagnostic.not_implemented] has it. Only a use of it is
            reported. *)

  type tag = { kind : Ast.tag_kind; entry : entity entry }
  (** A tag of a C header, such as `struct stat`. Tags have names of their own.
  *)

  (** Why a macro of a C header is not among what the header declares. *)
  type unusable_macro = Has_parameters | No_usable_expression

  (** What an [#include] names. *)
  type file =
    | Module of string
    | Headers of string list
        (** of C, each as it is written, with its brackets if it has them *)

  (** What the driver finds for an `#include`. *)
  type 'a included =
    | Included of 'a
    | Not_found
    | Cycle of Symbol.Module_id.t list
        (** The modules of the cycle, in the order they include each other,
            starting and ending with the same one: `a`, `b`, `a` if `a` includes
            `b` and `b` includes `a`. *)
    | Leads_to_root
        (** The module is the one that is compiled, so this is a cycle too. It
            is reported at the `#include` in that module which led here. *)
    | Headers_failed of string list  (** what is wrong with them *)
end

(** Which names the top level of a module has, and what each stands for.

    It is the first phase after parsing. It reads declarations and not function
    bodies: `Resolve` looks up the names in those, and `Interface` finds the
    types.

    {1 What a file gives}

    {v
    shape.clmi     type Point = struct { int x; int y; };
                   int area(Point corner);

    shape.clm      int area(Point corner) {
                       return corner.x * corner.y;
                   }
                   int hidden() {
                       return 1;
                   }
    v}

    {v
    of_interface shape.clmi          Point#0  area#1
            |
            |  what other modules see
            v
    of_implementation shape.clm      Point#0  area#1  hidden#2
                                              ------
                                              the same symbol, now with a
                                              definition
    v}

    So `shape::area` in another module is the function that `shape.clm` defines,
    though only the `.clmi` was read for it. `shape::hidden` is an error there.
    A module with no `.clmi` shows what is in its `.clm`.

    {1 What each declaration gives}

    {v
    module shape = #include "shape";     a module, shape
    module s = shape;                    an alias: s is the same module
    using shape::Point;                  Point alone is shape::Point
    using module shape;                  every name of shape can be used alone
    module cell(elem : Ord) { }          a functor, cell. It is no module, but has
                                         a name among them
    module type Ord { type Key; };       a module type: names that a module of
                                         it declares
    module type Ints = Ord<Key = int>;   an instance of it, with a symbol of its
                                         own for each name
    module ids : Ord = other;            a module, which is an instance of Ord
                                         too, and not other itself
    v}

    Other modules can use `shape`, `s`, `Ord`, `Ints` and `ids` through this
    one. What the two `using` bring in is only for this file. The `.clm` does
    not see what a `using` in its own `.clmi` brings in.

    {1 How a path is looked up}

    A name that stands alone is looked for in one place after the other, and the
    first that has it counts:

    {v
    area
      1  what the file declares             int area(int side);
      2  what a using names                 using shape::area;
      3  the modules that are opened        using module shape;
      4  in a module type, 1 to 3 again for what is around it
      5  what every module has              size_t
    v}

    A name that two modules in step 3 both have is an error where it is used,
    unless it is the same definition in both. A name in both step 1 and step 2
    is an error at the `using`.

    In a longer path every name but the last is a module. The first is looked
    for as above, and each of the others only in what the module before it
    declares:

    {v
    shape :: Point
      |        |
      |        +--- what shape declares, and not what a using in it names
      +------------ a module, by the steps 1 to 4
    v}

    {1 The order of declarations}

    A function can use a type, a function or a module that is declared below it.
    The path in a `using`, an alias or a module type sees only what is above it.
    Otherwise `module a = b;` and `module b = a;` would lead to each other. *)
module type S = sig
  include module type of struct
    include Types
  end

  type t
  (** A module as names see it: what it declares at its top level. It has no
      links to a syntax tree.

      A module type is a [t] too: what a module of it declares. *)

  (** What the name of a module stands for. A functor has its name among those
      of modules, so that a file can't have a module and a functor of one name.
  *)
  type module_ =
    | Plain of t  (** `module shape = #include "shape";` *)
    | Functor of t
        (** [module cell(elem : Ord) { type Cell = elem::Key*; }], with what its
            body declares. A path cannot go through it: `cell::Cell` is an
            error, as each application has a `Cell`. *)

  (** A module type as it is written, or what has one. See
      {!section-module_types}. *)
  type written =
    | Body of t  (** a list of declarations in braces *)
    | Refined of { base : t; result : t }
        (** `S<N = T>`, where [base] is `S`. The [result] has its own symbol for
            each of what [base] declares. *)
    | Ascribed of {
        base : t;
        result : t;
        implementation : t;
        at : Source.Span.t;  (** where the implementation is named *)
      }
        (** `module m : S = a;`, where [base] is `S`, [implementation] is `a`
            and [result] is `m`. `a` has each name that `S` declares, and it is
            for `Interface` to say whether the types agree. *)
    | Declared of { base : t; result : t }
        (** `module m : S;` in a `.clmi` or a module type, where [base] is `S`
            and [result] is `m`. For a `.clmi`, only the `.clm` says which
            module it is made from. *)
    | Defined of { declared : t; implementation : t; at : Source.Span.t }
        (** `module m = a;` in the `.clm`, for an `m` that the `.clmi` declares
            by its type. [declared] is the `m` of the `.clmi`, [implementation]
            is `a`, and [at] is where `a` is written. In the `.clm`, the name
            `m` finds [implementation]. *)
    | Parameter of { before : t; base : t; result : t }
        (** `elem : Ord` of a functor, where [base] is `Ord` and [result] is
            `elem`. [before] has the parameters before this one, which its
            module type can use. *)
    | Functor_body of { owner : Symbol.Owner.t; parameters : t; contents : t }
        (** the functor itself: [owner] is that of what it declares,
            [parameters] has a module for each, and [contents] is what the body
            declares *)

  type paired = { path : string list; declared : t; other : t }
  (** A module type and a module that has it, or two such modules, one inside
      the other. [path] is where they are: [[]] for the outermost two, and
      [[ "inner" ]] for the `inner` in each. See {!pair_with}. *)

  val empty : Symbol.Module_id.t -> t
  (** [empty id] is the module [id], with nothing declared in it. *)

  val id : t -> Symbol.Module_id.t
  (** Of the file it is from. *)

  val pp_name : Format.formatter -> t -> unit
  (** Its file's name, or its own for one that is in a file, for people. *)

  val header_files : t -> Path.t list
  (** [header_files m] is the headers that [m] was made from if it is a module
      of C's, and none for any other. *)

  (** {1 What a module declares}

      These look at one name in what a module declares itself. What a `using` in
      it names is not found. *)

  val find : string -> t -> entity entry option
  (** [find name m] is the function, variable, type or constant [name] in [m].
  *)

  val entities : t -> entity list
  (** [entities m] is the functions, variables, types and constants of [m], in
      the order of their names, without those that have been reported. *)

  val find_module : string -> t -> module_ entry option
  (** [find_module name m] is the module or functor [name] in [m], as `shape`
      after `module shape = #include "shape";`. For an alias it is the module
      itself. *)

  val find_module_type : string -> t -> t entry option
  (** [find_module_type name m] is what the module type [name] in [m] declares.
  *)

  (** {1:module_types Module types}

      {v
      module type Ord {                      Body: Key#0  Pair#1  compare#2
          type Key;
          type Pair = struct { Key* first; Key* second; };
          int compare(Pair* pair);
      }
      module type Ints = Ord<Key = int>;     Refined, with the base Ord and the
                                             result: Key#4  Pair#5  compare#6
      v}

      The index 3 is taken by the instance itself, see [Symbol.Instance_id].

      The result has a [Key] that is complete, a [Pair] that is another type,
      and a [compare] that takes it. Which types these are is for `Interface` to
      say. It goes through the syntax again, and finds each of the two by its
      offset with [written_module_type]. *)

  val within : around:t -> t -> t
  (** [within ~around m] is the names in the module type [m] and those [around]
      it, as the declarations in it see them. A name in [m] hides the one
      around. [m] can also be the parameters of a functor. *)

  type functor_body = {
    owner : Symbol.Owner.t;  (** of what the body declares *)
    names : t;  (** that the body sees *)
    decls : Ast.decl list;
  }

  val in_functor : Ast.module_decl -> t -> functor_body option
  (** [in_functor decl m] is the body of [decl], a functor in the file of [m].

      {v
      module cell(elem : Ord) {     the names of the body: Cell
          type Cell = elem::Key*;     around it, the parameters: elem
      }                                 around them, the file: Ord and cell
      v}

      It is [None] if [decl] is not a functor with a body, or was reported. *)

  val written : start:int -> t -> written option
  (** [written ~start m] is what is written at the offset [start] of the file of
      [m]: a module type, or a `module m : S = a;`, a functor or a parameter of
      one, whose offset is that of the declaration. It is [None] for a module
      type that is only a path, as in `module type A = B;`, and for one that has
      been reported. *)

  val pair_with : t -> t -> paired list
  (** [pair_with declared other] is the module type [declared] with [other], a
      module that has it or an instance of it. After them come the modules that
      [declared] has by their type, each with the one of its name in [other]:

      {v
      module type Outer {
          int count;
          module inner : Inner;
      }
      module x : Outer = a;

      []            Outer          a
      [inner]       Outer::inner   a::inner
      v}

      It leaves out a module that [other] does not have. *)

  val pair_module_types : paired list -> paired list list
  (** [pair_module_types pairs] is a list for each module type that is declared
      in one of [pairs], and that the two do not share. It pairs what the
      [declared] module calls it with what the [other] does, as {!pair_with}.

      {v
      module type Outer {
          type T;
          module type In { T* get(); }
      }
      module x : Outer = a;

      pairs                             []      Outer        a
      the only one of its module types  [In]    Outer::In    a::In
      v}

      They are not in [pairs], as no module has what they declare. Two names in
      [Outer] for one module type can also be two in [a], so each list only
      makes sense by itself, with [pairs] around it. *)

  val symbol_in : t -> Symbol.t -> Symbol.t option
  (** [symbol_in m symbol] is what [m] declares with the name of [symbol]. *)

  val counterpart : paired list -> Symbol.t -> Symbol.t option
  (** [counterpart pairs symbol] is what [symbol], which one of the [declared]
      modules has, is in the module that it is paired with: `a::count` for the
      `count` of `Outer`. *)

  val has_body : t -> Symbol.Body_id.t -> bool
  (** [has_body m id] is whether the struct or enum [id] is written in the
      module type [m], and so gets another id in an instance of [m]. For `Ord`
      it is true for its `Pair`, and false for a struct of the file that `Ord`
      only names. *)

  val instance_body : t -> Symbol.Body_id.t -> Symbol.Body_id.t
  (** [instance_body m id] is what the struct or enum [id] of the base of [m] is
      in [m]: for `Ints` and the `Pair` of `Ord`, the `Pair` of `Ints`. It
      raises if [m] is not the [result] of a [Refined] or an [Ascribed]. *)

  (** {1 Looking up a path} *)

  val lookup : Ast.path -> t -> (entity option, Source.Diagnostic.t) result
  (** [lookup path m] is what [path] stands for at the top level of [m], with
      the names that the `using`s of its file bring in. It is the error to
      report if there is nothing of that name:

      {v error: cannot find `hidden` in module `shape` v}

      It is [Ok None] when what is wrong has been reported, as where the module
      in the path was not found. *)

  val modules_along : Ast.path -> t -> (Token.t * t) list
  (** [modules_along path m] is each name in [path] that stands for a module,
      with that module, looked up as [lookup] does. For `draw::shape::Point` it
      is `draw` and `shape`. It stops at a name that is not found, and the last
      name is never among them. The language server uses it for a name in the
      middle of a path. *)

  val lookup_tag :
    Ast.ty_tag -> t -> (entity option, Source.Diagnostic.t) result
  (** [lookup_tag node m] is what `struct m::name` stands for, as [lookup] is
      for a path. The last name is looked for among the tags of the C header,
      and the keyword must be the one that the header has. *)

  (** {1 For the phases that come next} *)

  val abstract_type_in_module : Source.Span.t -> Source.Diagnostic.t
  (** [abstract_type_in_module span] is the error for a `type N;` that is
      neither in an interface nor in a module type. *)

  val next_index : t -> int
  (** [next_index m] is the first index that no symbol of the top level of [m]
      has. `Resolve` numbers the locals from there. *)

  val included_modules : Ast.decl -> string list
  (** [included_modules decl] is the name in each `module m = #include "name";`
      in [decl], also inside a module type. C headers are left out. `clam` finds
      the files of a program with it. *)

  (** {1 Reading a module} *)

  val of_headers :
    files:Path.t list ->
    tags:(string * tag) list ->
    unusable_macros:(string * unusable_macro) list ->
    (string * entity entry) list ->
    t
  (** [of_headers ~files ~tags ~unusable_macros entries] is the module that the
      headers [files] are, with the names [entries]. If a name is there twice,
      the last counts.

      {v
      struct point { int x; };         a tag, point
      int norm(struct point p);        an entry, norm
      #define LIMIT 3                  an entry, LIMIT
      #define TWICE(x) ((x) * 2)       an unusable macro, TWICE
      v}

      An unusable macro is only for the error when nothing else has its name:

      {v error: cannot use `TWICE`, a macro with parameters v} *)

  type include_ := file -> t included
  (** The module that an `#include` denotes in the file being read. The driver
      gives this function, as it is what reads files. *)

  val of_interface :
    Symbol.Module_id.t ->
    include_:include_ ->
    Ast.file ->
    t * Source.Diagnostic.t list
  (** [of_interface id ~include_ file] is what [file], the `.clmi` of the module
      [id], declares, and what there is to report. *)

  val of_implementation :
    Symbol.Module_id.t ->
    interface:t option ->
    include_:include_ ->
    Ast.file ->
    t * Source.Diagnostic.t list
  (** [of_implementation id ~interface ~include_ file] is what [file], the
      `.clm` of the module [id], declares, together with what its [interface]
      does. Function bodies are not read.

      It reports what the interface declares and nothing defines:

      {v
      error: missing definition of `h`, a function that the module's interface
      declares
      v} *)
end
