(** What the names of a file stand for, as the phases found it when they
    resolved each name. An editor asks it what the name at an offset is, and
    where a thing is declared, without looking at the syntax again.

    {v
    // shape.clmi
    type Point = struct { int x; int y; };   Point: Symbol, declared here,
                                                in a module
                                             x: Member 0 of the body at 13,
                                                declared here, in a module
    int sum(Point* p);                       sum: Symbol, declared here,
                                                in a module
    // main.clm
    module shape = #include "shape";         shape: Module, used here, as
                                                an alias declares nothing
    int first(shape::Point p) {              first: Symbol, declared here,
                                                in a module
                                             shape: Module, used here
                                             Point: Symbol, used here
                                             p: Symbol of the parameter,
                                                declared here, in a function
        auto copy = p;                       copy: Symbol of the variable,
                                                declared here, in a function
                                             p: the parameter, used here
        return copy.x + shape::sum(&copy);   copy: the variable, used here
    }                                        x: Member 0 of the body at 13
                                                of shape.clmi, used here
                                             shape: Module, used here
                                             sum: Symbol, used here
    v}

    `Modules` notes the name of each function, variable, type and enumerator
    that it declares outside of functions, with its symbol, the name of each
    module, functor and module type that it declares, and the names of each path
    of a module or a module type that it looks up ({!add_noted_by_modules}).
    `Interface` notes where each member of a body that it reads is declared, and
    the paths in the types and constants outside of functions ({!add_path}).
    `Resolve` notes where each parameter, variable, type and enumerator in a
    function is declared, the names of one word that use them, and the paths in
    functions and initializers. `Check` notes which member each name in a
    function stands for, as only it knows the type of `copy`. Each conses onto a
    list as it meets a name. The driver keeps the lists of each file, and makes
    a {!t} of them only when an editor asks for it ({!of_names}). If something
    is `deprecated`, [Deprecated_uses] goes through the list too. The `::` of a
    path is no name, and is never noted.

    A declaration also says where it is written ({!written_in}): in a function,
    in a module, or in the braces of a module type. A local of a function is a
    symbol declared in one, and what a module type declares has no code.

    {1 Why a sorted array}

    The list costs a cons and a {!name} for each name, in every compile,
    `Modules` a cons and a block of two fields for each name of a symbol that it
    declares, of five for each name of a module, a functor or a module type, and
    for each path that it looks up a cons and a block of one field around what
    the lookup made anyway. `Resolve` and `Interface` pay a cons for each path
    that they look up, with the {!path_looked_up} that the lookup made. The
    driver turns these into {!name}s when the table is made. Nothing else is
    done unless an editor asks. Then {!of_names} copies the list into an array,
    sorts it by where each name starts, and {!at} is a binary search: O(n log n)
    once, and O(log n) for each question. The list is not in the order of the
    text: each phase conses the names in the order in which it meets them, so
    the last one first, the lists of the phases are joined, and the members are
    declared as each body is finished. So it is sorted once, and not checked
    first.

    A map by offset would do the same, with a node for each name, also where
    nobody asks. Only the declarations are in maps too, by what they declare, as
    {!places} asks by that. *)

(** {1 Referents} *)

type member = {
  body_id : Symbol.Body_id.t;
      (** the struct, union or enum union that has it, which is the inner one
          for a member of an anonymous struct in another *)
  index : int;
      (** its place among the members of the body, as [Ty.all_members] lists
          them *)
}
(** A member or a case, as `x` of [type Point = struct { int x; int y; };] is
    the member 0 of the body of `Point`. *)

(** What a name stands for. *)
type referent =
  | Symbol of Symbol.t  (** `copy` in `auto copy = *p;`, or `sum` *)
  | Module of { name : string; module_ : Modules.t }
      (** the `inner` of `module inner : Any;`, by the [name] that the program
          has there: a module in a module type has no other *)
  | Functor of Symbol.Application.functor_
      (** where it is applied, or gets another name: the `cell` of `module b =
          coll::cell(int_ord);` *)
  | Module_type of { name : string; declares : Modules.t }
      (** the `Ord` of `module s : Ord = a;`, by the last [name] of its path *)
  | Member of member
      (** the `x` of `copy.x`, of [{ .x = 1 }], of `case .x(n):` and of
          [struct { int x; }] *)

val same : referent -> referent -> bool
(** [same a b] is whether [a] and [b] are one symbol, module, functor, module
    type or member. Two symbols are compared by their ids, two modules as
    {!Modules.same_module} does, and two members by their body and index.

    [a] and [b] can come from two checks, as these ids are the same in each
    check of one text. *)

(** A map by referent, in which two referents are one key where {!same} says
    they are one: a symbol by its id, a functor as
    {!Symbol.Application.compare_functors} orders it, a member by its body and
    index, a module in a {!Modules.Module_map}, and a module type in a
    {!Modules.Module_type_map}. The [name] of a module or a module type is not
    part of the key.

    It holds the declarations of {!places}, and a client can keep what it found
    for each referent in one, as [Semantic.Occurrences] does. *)
module Referent_map : sig
  type 'a t

  val empty : 'a t
  val find_opt : referent -> 'a t -> 'a option
  val add : referent -> 'a -> 'a t -> 'a t
end

(** {1 The names of a file} *)

(** Where a declaration is written, which says whether it has code and whether
    it is a local:

    {v
    module type Ord {
        int compare(int a, int b);     compare    In_module_type
    }
    int limit = 3;                     limit      In_module
    module counter {
        int count = 0;                 count      In_module
    }
    int twice(int n) {                 twice      In_module
        auto doubled = n * 2;          n and doubled   In_function
        return doubled;
    }
    v} *)
type written_in =
  | In_function
      (** in a function: a parameter, a variable, a type, an enumerator, or a
          member of a struct that the function declares *)
  | In_module
      (** outside of functions, at the top level of a file, or in the body of a
          module or a functor *)
  | In_module_type
      (** in the braces of a module type, which has no code: each module with
          the module type gives its own *)

val body_written_in : Symbol.Body_id.t -> written_in
(** [body_written_in body_id] is where the members of the body [body_id] are
    declared: [In_function] for a body in a function, and where its owner says
    for one outside of functions or in a C header: [In_module_type] if its owner
    is a [Module_type], and [In_module] for any other. *)

(** What a name does with its referent. *)
type site =
  | Declares_here of written_in
      (** the `x` of [struct { int x; }], and the `f` of `int f();` and of
          [int f() { return 1; }] *)
  | Uses_here
      (** the `x` of `copy.x`, and the `c` of `module c = b;`, an alias that
          names the module of `b` again *)

(** What a deprecated name is, for the warning. *)
type deprecated_kind =
  | Entity of Modules.entity_kind
  | Module
  | Functor
  | Module_type
  | Member  (** or a case of an enum union *)

type deprecated = {
  name : string;
  kind : deprecated_kind;
  says : Attributes.mark;  (** the text of the attribute *)
}

type deprecated_member_filled = { value : Source.Span.t; member : deprecated }
(** A [value] for a deprecated [member] that it does not name: the `2` of
    `Pair pair = { 1, 2 };`, if the second member of `Pair` is deprecated. No
    name is there for an editor, so it is not a {!name}. *)

type name = {
  span : Source.Span.t;
  referent : referent;
  site : site;
  bound_in : Modules.t option;
      (** For a name of a module, a functor or a module type, the module that
          has it among its names, which is where the name is bound: the file for
          both `t` in [module t = s; t::inner::Key k;], and `s` for `inner`. It
          is [None] for any other name, and where that module is not known. *)
  deprecated : deprecated option;
      (** What `[[deprecated]]` says at the declaration of what this names. It
          is [None] if there is none, and for a name that a `using` brings in,
          as `f` in `using old::f;`, as each use of that has it. *)
}
(** A name in the text, what it stands for, whether it declares that, and where
    it is bound. Two aliases of one module, `t` of [module t = s;] in two files,
    stand for one module, but are bound in two. *)

type path_looked_up = Modules.entity Modules.looked_up
(** A path that a phase looked up, as `shape::sum` in `shape::sum(p)`, as
    [Modules.lookup] gave it. A phase notes it in a compile with a cons and
    nothing else, as the lookup made it anyway. It has the tokens of the names,
    and not the path, as a node of the tree keeps all the nodes above it, which
    a compile would then keep to the end. *)

val note_path : path_looked_up -> path_looked_up list -> path_looked_up list
(** [note_path looked_up paths] is [paths] with [looked_up] if it has a name to
    note: the last name was found, or a module before it was. Otherwise it is
    [paths]. *)

val add_path : path_looked_up -> name list -> name list
(** [add_path looked_up names] is [names] and the names of the path that
    [looked_up] is for. For `shape::sum` it adds `shape`, which uses the module,
    and `sum`, which uses the function. A name that was not found adds nothing:
    `missing` in `shape::missing` does not, and `shape` there does. *)

val add_noted_by_modules : Modules.noted_name -> name list -> name list
(** [add_noted_by_modules noted names] is [names] and the names that `Modules`
    noted as [noted]:

    {v
    int area(Point corner);          area declares its symbol
    module a = coll::cell(ints);     a declares the module that cell makes,
                                     coll uses the module, cell the functor,
                                     and ints the module
    module cell(elem : Ord) { }      cell declares the functor, and elem
                                     the module of the parameter
    module pick = cell;              pick uses the functor
    module type Ord { type Key; }    Ord declares the module type
    module s : Ord<Key = int>;       Ord uses the module type, and Key the
                                     type of Ord
    using shape::{Point};            shape uses the module, and Point the
                                     type of shape
    v}

    A name that declares a symbol is written in a module type if the symbol's
    owner is a [Module_type], as a symbol in the braces of one has, and in a
    module otherwise. One that declares a module, a functor or a module type is
    written where the owner that `Modules` noted with it says, by the same rule.
    An alias, as `c` in `module c = b;`, uses the module of `b`: it declares
    nothing new. As in {!add_path}, a name of a path that was not found adds
    nothing. Each name of a module, a functor or a module type has the module
    that binds it ([bound_in]). *)

type t
(** The names of one file that the phases noted. *)

val of_names : name list -> t
(** [of_names names] is the names [names] of one file, in any order. It costs
    O(n log n) for n names. A name that is noted twice, as where the check looks
    at an expression twice, is kept once. A name that stands for several things
    is kept once for each: `inner` in `using lib::inner;`, where `lib` has
    [int inner = 3;] and [module inner { int depth = 1; }], stands for the
    variable and the module. *)

val at : t -> Source.Offset.t -> name list
(** [at t offset] is the name whose span has the byte at [offset] in it, once
    for each thing that it stands for. That is one name but for a name of a
    `using` that brings in several things. It is empty where no name was noted:
    on a space, on a keyword, and on a name that the phases do not note yet. *)

type place = { span : Source.Span.t; written_in : written_in }
(** A name that declares something, and where that declaration is written. *)

val places : t -> referent -> place list
(** [places t referent] is each name in the file that declares [referent], in
    the order of the text: the `x` of [struct { int x; }] for a member, the
    `copy` of `auto copy = p;` for a variable, and both `f` of `int f();` and
    [int f() { return 1; }] for a function that is declared and then defined.
    For a module, a functor or a module type it is each name of a declaration
    that makes it: `cell` of [module cell(elem : Ord) { }] in a [.clm] and of
    `module cell(elem : Ord) : Ord;` in its [.clmi], which are one functor, `a`
    of [module a { }], and not `b` of `module b = a;`, which uses it. A file is
    made by no declaration, so [module shape = #include "shape";] is not a place
    of it.

    It is empty if [referent] is declared in another file. It is empty too for
    what no name declares: a member of a body that an instance of a module type
    makes, or that is read from a C header, and a symbol that a module has from
    its module type. *)
