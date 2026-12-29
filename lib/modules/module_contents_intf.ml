(** What [Module_contents] is made of. [Types] and [Reading] are the part that
    [Modules] shows to the other phases, with a type [t] that they can't look
    into. *)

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

(** What a module is inside this library. {!Reading} says what each constructor
    stands for. *)
module Representation = struct
  include Types
  module Names = String.Map
  module Offsets = Map.Make (Int)

  type 'a named = { entry : 'a entry; span : Source.Span.t }
  (** What a `using` gives a name, and where. *)

  type t = {
    id : Symbol.Module_id.t;
    header_files : Path.t list;
    entities : entity entry Names.t;
    modules : module_ entry Names.t;
    undefined_modules : String.Set.t;
        (** those that the interface declares by their module type *)
    module_types : t entry Names.t;
    own_module_types : String.Set.t;
        (** those that are made in it, and can use what it declares. The others
            are names for one from outside. *)
    tags : tag Names.t;
    unusable_macros : unusable_macro Names.t;
    used : used;  (** by its own file, and not seen by other modules *)
    next_index : int;
    bodies : bodies;
    around : t option;  (** what a module type sees *)
    written : written Offsets.t;  (** the module types in the file, by offset *)
  }

  (** Which bodies of structs and enums are its own, which [has_body] asks. *)
  and bodies =
    | Of_file  (** a file: all that have the id of the module *)
    | Written_in of { origin : Symbol.Body_id.origin; span : Source.Span.t }
        (** a module type that is written, or the body of a functor: those that
            start in its span *)
    | Instance of { instance : Symbol.Instance_id.t; owner : Symbol.Owner.t }
        (** a `S<N = T>`, or the `m` of a `module m : S = a;`: those of that
            instance, which belong to [owner] *)

  and module_ = Plain of t | Functor of t

  and written =
    | Body of t
    | Refined of { base : t; result : t }
    | Ascribed of {
        base : t;
        result : t;
        implementation : t;
        at : Source.Span.t;
      }
    | Declared of { base : t; result : t }
    | Defined of { declared : t; implementation : t; at : Source.Span.t }
    | Parameter of { before : t; base : t; result : t }
    | Functor_body of { owner : Symbol.Owner.t; parameters : t; contents : t }

  and used = {
    named_entities : entity named Names.t;
    named_modules : module_ named Names.t;
    named_module_types : t named Names.t;
    opened : opened list;  (** in the order they are written *)
  }

  and opened = { path : string; contents : t option }
  (** [contents] is [None] when the module has been reported. *)

  type paired = { path : string list; declared : t; other : t }
end

open Types

(** What other phases can do with a module without looking for a path in it. *)
module type Reading = sig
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
      offset with [written]. *)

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

  val next_index : t -> int
  (** [next_index m] is the first index that no symbol of the top level of [m]
      has. `Resolve` numbers the locals from there. *)
end

module type S = sig
  include module type of struct
    include Representation
  end

  include
    Reading
      with type t := t
       and type module_ := module_
       and type written := written
       and type paired := paired

  val nothing_used : used
  (** What a file with no `using` brings in. *)

  val find_module_type : string -> t -> t entry option
  (** [find_module_type name m] is what the module type [name] in [m] declares.
  *)

  (** {1 Whether two names stand for one thing}

      A `using` can give a name twice if it is the same thing both times. What
      has been reported is the same as anything, so that it is not reported
      again. *)

  val same_entity : entity entry -> entity entry -> bool
  (** [same_entity a b] compares two functions, variables, types or constants by
      their symbols. *)

  val same_module : module_ entry -> module_ entry -> bool
  (** [same_module a b] compares two modules. A file is one module wherever it
      is included. One that is given a module type is another one than the
      module that it is made from. *)

  val same_module_type : t entry -> t entry -> bool
  (** [same_module_type a b] is whether both are names for one module type that
      is written once. Two that only declare the same are different here. *)
end
