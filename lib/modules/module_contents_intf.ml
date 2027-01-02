(** What [Module_contents] is made of. [Types] and [Reading] are the part that
    [Modules] shows to the other phases, with a type [t] that they can't look
    into. *)

module Types = struct
  (** By the path of a module from one that it is in. *)
  module Paths = Map.Make (struct
    type t = string list

    let compare = List.compare String.compare
  end)

  (** What a name is. A [Constant] is an enumerator, or a macro of a C header
      with a value. *)
  type entity_kind = Function | Variable | Type | Constant

  (** What asks for the names that a module or a functor has to have. The errors
      name it, and are at what lacks something.

      {v
      // lib.clmi
      module s : { int get(); };
      module cell(elem : Any) : { int get(); };

      // lib.clm
      module type Less { int other(); }

      module s : Less { ... }              `Less` lacks `get`
      v} *)
  type asked_by =
    | Given_module_type
        (** the `S` of `module s : S = shape;`, or that of `module s : S;` for
            `module s = shape;` in the `.clm` *)
    | Functor_in_interface
        (** `cell` of the `.clmi`, for a definition with no module type *)
    | Functor_in_module_type
        (** the same, where `cell` is declared in the module type of the module
            around it *)
    | Module_in_interface
        (** `s` of the `.clmi`, for the `Less` above. So it is for a functor. *)
    | Module_in_module_type
        (** the same, where `s` is declared in the module type of the module
            around it *)

  (** Whether a definition is still owed for what is declared:

      {v
      shape.clmi    int area(Point p);         Needs_definition
                    extern int putchar(int c); Extern
                    type Canvas;               Needs_definition
                    type Point = int[2];       Defined
                    constexpr int twice(int n) {
                        return 2 * n;
                    }                          Defined
      shape.clm     int area(Point p) {
                        return p[0] * p[1];
                    }                          area is Defined now
                    type Canvas = int*;        Canvas is Defined now
      v}

      What is owed at the end of the `.clm` is an error. *)
  type completeness =
    | Defined
    | Extern  (** C has it. So this is only for a function or a variable. *)
    | Needs_definition

  (** When two entities of one name are one, where two modules that are opened
      both have it:

      {v
      module stdio = #include "<stdio.h>";
      module stdlib = #include "<stdlib.h>";
      using module stdio;
      using module stdlib;

      size_t n = 3;        one size_t: both stand for `unsigned long`
      v}

      Each import has its own symbol for a typedef, so the two symbols of
      `size_t` differ. C allows a typedef again with the same type (C23 6.7p3),
      so they are one name. *)
  type sameness =
    | Same_symbol  (** equal only to the entity of the same symbol *)
    | Same_c_type of Ty.slot
        (** A typedef or a tag of a C header, for the type that it stands for.
            It is equal to any other of these with the same type. *)

  type entity = {
    symbol : Symbol.t;
    kind : entity_kind;
    completeness : completeness;
    sameness : sameness;
    deprecated : Attributes.mark option;
        (** `[[deprecated]] int next();`, on the first declaration. What a
            module has from a module type has what that says. For a name of a C
            header it is [None], as clang warns of those. *)
  }
  (** A function, a variable, a type or a constant that a module declares. *)

  (** How a C header says that a name must not be used:
      `__attribute__((unavailable("use `next`")))`, or the `error` that is only
      for functions. *)
  type forbidding_mark = Marked_unavailable | Marked_error

  type forbidden = {
    name : string;  (** ["before"] *)
    mark : forbidding_mark;
    text : string;  (** ["use `next`"], or empty if the header does not say *)
  }

  (** Why nothing can use what a C header declares. *)
  type unusable =
    | Not_implemented of string
        (** what is not implemented, as [Diagnostic.not_implemented] has it:
            ["`scale`, which uses the C type `_Complex double`, is"] *)
    | Forbidden of forbidden
    | Macro_with_forbidden of { macro : string; uses : forbidden }
        (** `FORMER`, after `#define FORMER before` *)

  (** What a name stands for. *)
  type 'a entry =
    | Known of 'a
    | Unknown
        (** It is declared, but by something that has been reported, as `m` in
            `module m = #include "missing";`. A use of it is not an error of its
            own. *)
    | Unusable of unusable
        (** It is declared by a C header, but no program can use it. Only a use
            of it is reported. *)

  type tag = { kind : Ast.tag_kind; entry : entity entry }
  (** A tag of a C header, such as `struct stat`. Tags have names of their own.
  *)

  (** Why a macro of a C header is not among what the header declares. *)
  type unusable_macro = Has_parameters | No_usable_expression

  (** Where the module that an [#include] names is looked for. *)
  type module_name =
    | Beside of string
        (** `#include "net/tcp"`: only in the directory of the including file *)
    | In_include_paths of string
        (** `#include "<std/io>"`: in each [-I] directory, in order. The name is
            without its brackets, `std/io`. *)

  (** What an [#include] names. *)
  type file =
    | Module of module_name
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
  module Functor_map = Symbol.Application.Functor_map
  module Functor_set = Symbol.Application.Functor_set

  (** What a name is that a module does not have. *)
  type other_names =
    | Not_declared
    | Not_known
        (** as in the `s` of `module s = #include "missing";`, which the
            interface declares. It could have any name. *)

  (** Which bodies of structs and enums are its own, which [has_body] asks. *)
  type bodies =
    | Of_file  (** a file: all that have the id of the module *)
    | Written_in of braces
        (** a module type that is written, or the body of a functor, which are
            no modules *)
    | Module_body of {
        instance : Symbol.Instance_id.t;
        owner : Symbol.Owner.t;
        braces : braces;
      }
        (** [module counter { int count = 0; }]. The [instance] is the module's
            own, as it is a module that can be given to a functor. *)
    | Instance of {
        instance : Symbol.Instance_id.t;
        owner : Symbol.Owner.t;
        names : names;
        applied : applied option;
      }
        (** a `S<N = T>`, or the `m` of a `module m : S = a;`: those of that
            instance, which belong to [owner]. With [applied], it is what an
            application of a functor makes, or a module in that. *)

  and braces = {
    module_id : Symbol.Module_id.t;
    origin : Symbol.Body_id.origin;
    span : Source.Span.t;
    inherited : Symbol.Instance_id.t option;
  }
  (** What is written in braces: the bodies that start in the span, in the
      [.clmi] or the [.clm] of the module [module_id]. Two module types can have
      one span, each in a file of its own. A functor with a module type also has
      those that its body inherits, which are of the instance [inherited]. *)

  and names =
    | Own
    | Of_parameter
        (** `module inner = elem;` in the body of a functor, and what an
            application has for it. It is a module of its own, whose names have
            the symbols of `elem`, or of the argument. *)

  and applied = { application : Symbol.Application.t; of_ : bodies }
  (** Its bodies are those in the functor, [of_], with the application. In

      {v
      module map(elem : Ord) {
          module down = reversed(elem);
          module hidden : Ord = elem;
      }
      module a = map(int_ord);
      v}

      `a` has `map(int_ord)` with the whole body of `map`, `a::hidden` has it
      with the `hidden` of that body, and `a::down` has `reversed(int_ord)` with
      the body of `reversed`. *)

  let compare_braces a b =
    Order.lexicographic
      [
        (fun () -> Symbol.Module_id.compare a.module_id b.module_id);
        (fun () -> Stdlib.compare a.origin b.origin);
        (fun () -> Stdlib.compare a.span b.span);
        (fun () ->
          Option.compare Symbol.Instance_id.compare a.inherited b.inherited);
      ]

  (** An instance has one owner, one way to be made and one place where it is
      written, so its id says which it is. *)
  let compare_bodies a b =
    match (a, b) with
    | Of_file, Of_file -> 0
    | Written_in a, Written_in b -> compare_braces a b
    | Module_body { instance = a; _ }, Module_body { instance = b; _ }
    | Instance { instance = a; _ }, Instance { instance = b; _ } ->
        Symbol.Instance_id.compare a b
    | Of_file, (Written_in _ | Module_body _ | Instance _)
    | Written_in _, (Module_body _ | Instance _)
    | Module_body _, Instance _ ->
        -1
    | Written_in _, Of_file
    | Module_body _, (Of_file | Written_in _)
    | Instance _, (Of_file | Written_in _ | Module_body _) ->
        1

  let same_bodies a b = compare_bodies a b = 0

  (** By where a module type is written, or which instance it is. *)
  module Module_types = Map.Make (struct
    type t = bodies

    let compare = compare_bodies
  end)

  (** Where a module is that another one names. What a file includes is not a
      part of it, so that what is known of a file stays small, whatever is below
      it:

      {v
      module shape = #include "shape";      File shape
      module order { int compare(); }       Here, what is in the braces
      module c = #include "<stdio.h>";      Headers, `<stdio.h>` and this file
      v}

      [Loaded] has the module of a [File] and of [Headers]. *)
  type 'a place =
    | Here of 'a
    | File of Symbol.Module_id.t  (** the whole of what [Loaded] has for it *)
    | Headers of header_import  (** the whole of what [Loaded] has for it *)

  and header_import = {
    files : Symbol.Header_id.t list;  (** in the order that they are included *)
    included_by : Symbol.Module_id.t;
        (** Each C file has its own copy of a `static` variable, so the names of
            one header differ in each file that includes it. See
            {!Symbol.include_by}. *)
  }

  type t = {
    id : Symbol.Module_id.t;
    header_files : Symbol.Header_id.t list;
    included_by : Symbol.Module_id.t option;
        (** the file with the `#include`, for a module of C headers that
            [Loaded] has *)
    entities : entity entry Names.t;
    modules : module_ place entry Names.t;
    undefined_modules : String.Set.t;
        (** those that the interface declares by their module type. Once the
            `.clm` is read, those that it does not define, or not rightly, which
            is reported. *)
    module_types : t entry Names.t;
    deprecated_modules : Attributes.mark Names.t;
        (** the names in [modules] with the attribute. It is about the name, and
            not about the module: after `module b = a;`, `b` is another one. *)
    deprecated_module_types : Attributes.mark Names.t;
    other_names : other_names;
    given_types : String.Set.t;
        (** `Key` for `S<Key = int>`: a body with this module type defines it
            all the same *)
    tags : tag Names.t;
    unusable_macros : unusable_macro Names.t;
    used : used;  (** by its own file, and not seen by other modules *)
    first_index : int;
        (** What is made in it has the indices from here to [next_index], also
            in a module type inside it. *)
    next_index : int;
    bodies : bodies;
    around : t option;  (** what a module type sees *)
    alias_of : alias option;
        (** what `again` is in a module type with `module again = order;`. See
            {!aliased}. *)
    written : written Source.Offset.Map.t;
        (** what was made of a declaration of the file, by its offset *)
    defined_by_others : defined_by_another Functor_map.t;
        (** by the functor that each defines *)
    applied_as : applied_as option;
        (** for one that a functor makes. The functor itself is in [bodies]. *)
    whole : t option;
        (** The same module with what it hides. A functor of a parameter shows
            what its declaration says, and not all that the one has which is
            given for it. Types that it shows can use what it hides. *)
    given_functors : defined_by_another list;  (** see {!given_functors} *)
    shown_functors : shown_functor list;  (** see {!shown_functors} *)
  }

  and applied_as = {
    arguments : argument list;
    functor_in : Symbol.Instance_id.t option;
        (** the module that the functor is in: `a`, for `module p =
            a::inner(int_ord);` *)
    made : Symbol.Instance_id.t;  (** as in {!around} *)
  }

  and alias = {
    module_ : t place;
    start : t place option;
        (** What the first name of the path stands for: `o` for `module p =
            o::inner;`. A parameter with this module type has a `p` of its own
            if it has the `o`. *)
  }
  (** What an alias in a module type stands for. *)

  and module_ = Plain of t | Functor of applicable

  and applicable = {
    functor_ : Symbol.Application.functor_;
    takes : taken iarray;
    makes : t;
    around : around option;
        (** for one in a module that an application makes, as `a::inner` *)
  }

  and taken = Module_of of { base : t; result : t } | Reported

  and around = {
    application : Symbol.Application.t;
    made : Symbol.Instance_id.t;
    module_ : Symbol.Instance_id.t;
        (** the same module, as [bodies] has it. In an application, the modules
            of the body are made again: they are numbered as all that is made
            there, and [made] says which of the body each is. *)
    made_in : Symbol.Application.functor_ option;
        (** the functor whose body has the application, if one has *)
    arguments : argument list;
    becomes : becomes;
    module_types : t Module_types.t;
    outer : around option;  (** the application around the functor `outer` *)
  }
  (** The application of the functor around another one:

      {v
      module outer(elem : Ord) {
          module keys = sorted(elem);
          module inner(other : Ord) {
              module mine = keys;
          }
      }
      module a = outer(int_ord);
      module p = a::inner(long_ord);
      v}

      For `a::inner`, [application] is `outer(int_ord)` and [made] is `a`. What
      `inner` declares has the names of the body of `outer` in it, and [becomes]
      says what the modules there are now: `elem` is `int_ord`, and `keys` is
      `a::keys`, which is what `p::mine` stands for. *)

  and becomes = {
    instances : t place Symbol.Instance_id.Map.t;
    functors : applicable Functor_map.t;
    given_arguments : Symbol.Application.argument Symbol.Instance_id.Map.t;
        (** which argument each parameter has, and each module in one *)
    names : entity entry Symbol.Map.t;
        (** What each name in these modules has become. Another module can have
            the name too. With `module inside = o;` in the body of `keep`, the
            names of [k::inside] are those of [down] in

            {v
            module map(elem : Ord) {
                module down = reversed(elem);
                module k = keep(down);
            }
            module a = map(int_ord);
            v}

            and so those of `a::k::inside` have to be those of `a::down`. *)
    made_inside : Symbol.Application.made_inside;
        (** what applications become, by what is given for the parameters here.
            So what adds a parameter starts with an empty one. *)
  }
  (** What each module has become, by its instance, and each functor. *)

  (** What was made of a declaration, for the phases that read it again. *)
  and written =
    | Body of t  (** a module type in braces, and what it declares *)
    | Refined of { base : t; result : t }
    | Ascribed of {
        base : t;
        result : t;
        implementation : t place;
        at : Source.Span.t;
      }
    | Named_parameter of { parameter : t; result : t; at : Source.Span.t }
        (** `module inner = elem;` in the body of a functor *)
    | Declared of { base : t; result : t }
    | Defined of {
        declared : t;
        implementation : t place;
        at : Source.Span.t;
        asked_by : asked_by;
      }
    | Parameter of { before : t; base : t; result : t }
        (** `elem : Ord` of a functor. [before] has the parameters before it. *)
    | Module_header of { contents : t; ascription : ascription option }
        (** [module counter { ... }], where [contents] is what the body declares
        *)
    | Functor_header of {
        functor_id : Symbol.Application.functor_;
        parameters : t;
        contents : t option;
        ascription : ascription option;
        defines : functor_definition option;
        given_functors : defined_by_another list;
      }
        (** a functor: [parameters] has a module for each, and [contents] is
            what the body declares, if it has one *)
    | Applied_functor of application  (** `cell(int_ord)` *)

  and ascription =
    | Without_body of { base : t; result : t; at : Source.Span.t }
    | With_body of {
        base : t;
        inherited : t;
        result : t option;
        at : Source.Span.t;
      }
    | Of_interface of {
        declared : t;
        inherited : t;
        arguments : argument list;
        at : Source.Span.t;
      }
    | Of_declaration of { declared : t; inherited : t; at : Source.Span.t }

  and functor_definition = {
    arguments : argument list;
    declared : t;
    shown : t;
    at : Source.Span.t;
  }

  and argument = {
    parameter : t;
    given : t place;
    identities : Symbol.Application.argument Paths.t;
    at : Source.Span.t;
  }

  and paired_functor = {
    path : string list;
    declared : applicable;
    other : applicable;
  }

  and kept_pair = { path : string list; declared : t; other : t place }
  and paired = { path : string list; declared : t; other : t }

  and application = {
    application_id : Symbol.Application.t;
    arguments : argument list;
    around : around option;
    result : t;
    pairs : kept_pair list;
    named_parameters : kept_pair list;
    by_functors_of_parameters : kept_pair list;
    shown : kept_pair list;
    applied_again : application list;
    at : Source.Span.t;
  }

  and shown_functor = {
    of_parameter : applicable;
    in_module : in_module option;
    in_result : applicable;
    made_by : application;
    inside : shown_functor list;
  }

  and in_module = { takes : taken iarray; around : around }

  and defined_by_another = {
    functor_id : Symbol.Application.functor_;
    path : string list;
    within : t option;
    is_sealed : bool;
    definition : functor_definition;
    application : application;
  }

  and 'a named = { entry : 'a entry; span : Source.Span.t; source : source }
  (** What a `using` gives a name, and where. *)

  and source = {
    contents : t place option;  (** [None] when the module has been reported *)
    start : t place option;
        (** the module that the path to it starts at, as `elem` in `using module
            elem::inner;` *)
  }
  (** The module that a `using` takes names from. *)

  and used = {
    named_entities : entity named Names.t;
    named_modules : module_ place named Names.t;
    named_module_types : t named Names.t;
    opened : opened list;  (** in the order they are written *)
  }

  and opened = { path : string; source : source }

  type instantiated = { base : t; result : t; at : Source.Span.t }

  type module_with_type =
    | Ascribed of {
        base : t;
        result : t;
        implementation : t;
        at : Source.Span.t;
      }
    | Named_parameter of { parameter : t; result : t; at : Source.Span.t }
    | Declared of instantiated

  type defined_module = {
    declared : t;
    implementation : t;
    at : Source.Span.t;
    asked_by : asked_by;
  }

  type application_around = {
    application_id : Symbol.Application.t;
    made : Symbol.Instance_id.t;
    arguments : argument list;
  }

  type parameter = {
    syntax : Ast.functor_param;
    module_type : instantiated;
    seen : t;
  }

  type body = { names : t; owner : Symbol.Owner.t; decls : Ast.decl list }
  type module_with_body = { ascription : ascription option; body : body }

  type functor_ = {
    syntax : Ast.module_decl;
    functor_id : Symbol.Application.functor_;
    parameters : parameter list;
    ascription : ascription option;
    seen_by_ascription : t;
    body : body option;
    defines : functor_definition option;
    given_functors : defined_by_another list;
  }
end

open Types

(** What other phases can do with a module without looking for a path in it. *)
module type Reading = sig
  type t
  (** A module as names see it: what it declares at its top level. It has no
      links to a syntax tree.

      A module type is a [t] too: what a module of it declares. *)

  type 'a place
  (** Where a module is that is kept in another one. A file that is included is
      kept by its id, and C headers by their files and the file that includes
      them. {!Loaded.at} finds both. *)

  (** The modules that were read so far: those of Clam by their ids, and those
      of C headers by their files and who includes them. A module does not
      contain what it includes. In

      {v
      // shape.clmi
      module point = #include "point";
      type Box = struct { point::Point low; point::Point high; };

      // main.clm
      module shape = #include "shape";
      shape::point::Point origin = { 0, 0 };
      v}

      `shape` is kept in `main` by its id, and `point` in `shape` by its own. So
      what is known of `shape` is as large whatever `point` declares, and
      whatever that includes. To find `shape::point::Point`, each of the two is
      looked up here.

      It is a value, and the one with all that a module reaches has to be given
      to each function that can go from a module to another one. One that has
      more in it does as well. *)
  module Loaded : sig
    type module_ := t
    type t

    val empty : t

    val add : module_ -> t -> t
    (** [add m loaded] has the file [m] too, as others see it: its `.clmi`, or
        its `.clm` if it has none. It raises if [loaded] has a file with the id
        of [m], as those that name it could mean either. *)

    val add_headers : included_by:Symbol.Module_id.t -> module_ -> t -> t
    (** [add_headers ~included_by m loaded] has the C headers [m] too, as the
        file [included_by] includes them: each name in them remembers that file
        ({!Symbol.include_by}). The names are only made when {!at} first asks
        for them. If [loaded] has these headers for this file already, as its
        `.clmi` and its `.clm` can both include them, it stays as it is. *)

    val headers :
      files:Symbol.Header_id.t list ->
      included_by:Symbol.Module_id.t ->
      t ->
      module_
    (** [headers ~files ~included_by loaded] is the module of the C headers
        [files], as the file [included_by] includes them. It raises if
        {!add_headers} did not add it. *)

    val at : module_ place -> t -> module_
    (** [at place loaded] is the module at [place]. It raises if that is a file
        or an import of C headers which [loaded] does not have. *)
  end

  type around
  (** The application that made the module which a functor is in: that of `a`
      for `a::inner`. *)

  (** What the name of a module stands for. A functor has its name among those
      of modules, so that a file can't have a module and a functor of one name.
  *)
  type module_ =
    | Plain of t  (** `module shape = #include "shape";` *)
    | Functor of applicable
        (** [module cell(elem : Ord) { type Cell = elem::Key*; }]. A path cannot
            go through it: `cell::Cell` is an error, as each application has a
            `Cell`. *)

  and applicable = {
    functor_ : Symbol.Application.functor_;  (** which one it is *)
    takes : taken iarray;  (** one for each parameter, in order *)
    makes : t;
        (** what an application of it declares: what its module type lists, or
            else all that its body declares *)
    around : around option;
        (** for a functor in a module that an application makes, what
            {!applications_around} gives *)
  }
  (** What another file has to know of a functor to apply it. *)

  (** A parameter, as an application sees it. *)
  and taken =
    | Module_of of { base : t; result : t }
        (** for `elem : Ord`, the [base] is `Ord` and the [result] is the `elem`
            that the body uses *)
    | Reported  (** its module type or its name has a mistake *)

  type instantiated = { base : t; result : t; at : Source.Span.t }
  (** An instance of the module type [base], which what is written [at] makes.
      The [result] has its own symbol for each of what [base] declares. See
      {!section-module_types}. *)

  (** A module that has a module type. [result] is `m`, and [base] is `S`. *)
  type module_with_type =
    | Ascribed of {
        base : t;
        result : t;
        implementation : t;
        at : Source.Span.t;  (** where the implementation is named *)
      }
        (** `module m : S = a;`, where [implementation] is `a`. `a` has each
            name that `S` declares, and it is for `Interface` to say whether the
            types agree. *)
    | Named_parameter of { parameter : t; result : t; at : Source.Span.t }
        (** `module m = elem;` in the body of a functor, where [parameter] is
            the parameter `elem`, or a module in one. [result] has the names of
            [parameter], with the same symbols. [at] is where `elem` is written.
        *)
    | Declared of instantiated
        (** `module m : S;` in a `.clmi` or a module type. For a `.clmi`, only
            the `.clm` says which module it is made from. *)

  type defined_module = {
    declared : t;
    implementation : t;
    at : Source.Span.t;
    asked_by : asked_by;
  }
  (** `module m = a;` in the `.clm`, for an `m` that the `.clmi` declares by its
      type. [declared] is the `m` of the `.clmi`, [implementation] is `a`, and
      [at] is where `a` is written, or the module type that is given to `m`
      here. [asked_by] is what the errors at [at] speak of. In the `.clm`, the
      name `m` finds [implementation]. *)

  type parameter = {
    syntax : Ast.functor_param;
    module_type : instantiated;
        (** for `elem : Ord`, the [base] is `Ord`, the [result] is `elem`, and
            it is made at the whole parameter *)
    seen : t;
        (** the names that its module type sees: the parameters before it, and
            around them the file *)
  }
  (** A parameter of a functor. *)

  type argument = {
    parameter : t;  (** the `elem` that the body of the functor uses *)
    given : t place;  (** `int_ord` *)
    identities : Symbol.Application.argument Paths.t;
        (** Which argument [given] is, at the path [[]], and each module in it
            that the parameter has. In

            {v
            module map(elem : Ord) {
                module down = reversed(elem);
                module keys = sorted(down);
            }
            module a = map(int_ord);
            v}

            `a::keys` is made from `a::down`. But the types in it are those of
            `sorted(map(int_ord)::down)`, which [given] alone does not say. *)
    at : Source.Span.t;  (** where `int_ord` is written *)
  }
  (** An argument in `cell(int_ord)`. *)

  (** The module type that is written for a body in braces, or in a `.clmi`,
      where `CellOf<Key = elem::Key>` is that of `cell`:

      {v
      // coll.clmi
      module cell(elem : Ord) : CellOf<Key = elem::Key>;            Without_body
      module declared : Ord;

      // coll.clm
      module cell(elem : Ord) { ... }                               Of_interface
      module other(elem : Ord) : CellOf<Key = elem::Key> { ... }    With_body
      module declared { ... }                                       Of_declaration
      module counter : { int add(int n); } { ... }                  With_body
      v}

      A body has an instance of the module type, [inherited]: the types,
      constants, modules and module types that the module type defines. Another
      instance is what the users of the functor or the module see.

      [at] is where the module type is written, or the name of the functor if it
      has none. *)
  type ascription =
    | Without_body of { base : t; result : t; at : Source.Span.t }
        (** [result] is the instance of [base] for the users *)
    | With_body of {
        base : t;
        inherited : t;
        result : t option;
            (** the instance for the users, or [None] if the body has not all
                that [base] lists, which is reported *)
        at : Source.Span.t;
      }
    | Of_interface of {
        declared : t;  (** the [result] in the `.clmi` *)
        inherited : t;
        arguments : argument list;
            (** each parameter of the `.clmi`, with the one that the body has
                for it, if that is right *)
        at : Source.Span.t;
      }
        (** The body has no module type of its own, so users in this file see
            all of it. *)
    | Of_declaration of { declared : t; inherited : t; at : Source.Span.t }
        (** The same for [module counter { ... }], where `module counter : S;`
            in the `.clmi`, or in the module type of the module around it, is
            the [declared] one. What that says can name the parameters of a
            functor around the module, and it has none itself. *)

  type functor_definition = {
    arguments : argument list;
        (** each parameter that is written here, with the one of the `.clmi` as
            what is given for it: `e` with `elem` *)
    declared : t;  (** what the `.clmi` says that the functor makes *)
    shown : t;
        (** what an application in this file has: the module type that is
            written here, or everything in the body *)
    at : Source.Span.t;  (** as for {!ascription} *)
  }
  (** The definition of a functor that the `.clmi` declares:

      {v
      // coll.clmi
      module cell(elem : Ord) : CellOf<Key = elem::Key>;

      // coll.clm
      module cell(e : HasKey) { ... }
      v}

      It is right if [cell(elem)], for the `elem` of the `.clmi`, has all that
      `CellOf<Key = elem::Key>` declares. *)

  type body = {
    names : t;  (** that the declarations see *)
    owner : Symbol.Owner.t;  (** of what they declare *)
    decls : Ast.decl list;
  }
  (** What a file declares, or a module or a functor in its braces:

      {v
      int limit = 3;
      module counter {                    the names of the body: count
          int count = 0;                    around them, the file: limit and
      }                                       counter
      v} *)

  type module_with_body = { ascription : ascription option; body : body }
  (** [module counter { ... }] or [module counter : S { ... }]. *)

  type paired_functor = {
    path : string list;
    declared : applicable;
    other : applicable;
  }
  (** Two functors: the one that a module type declares, and the one of that
      name in a module that has it. The [path] ends with the name. *)

  type kept_pair = { path : string list; declared : t; other : t place }
  (** A {!paired} as an {!application} has it. {!pairs_at} gives the two
      modules. *)

  type paired = { path : string list; declared : t; other : t }
  (** A module type and a module that has it, or two such modules, one inside
      the other. [path] is where they are: [[]] for the outermost two, and
      [[ "inner" ]] for the `inner` in each. See {!pair_with}. *)

  type application = {
    application_id : Symbol.Application.t;  (** which types it makes *)
    arguments : argument list;  (** one for each parameter, in order *)
    around : around option;
        (** for the functor `a::inner`, the application that made `a` *)
    result : t;  (** the module that is made *)
    pairs : kept_pair list;
        (** what the functor makes, which is its module type if it has one, with
            the [result]. After it comes each module in that which has a module
            type, with the one of its name in the [result]. *)
    named_parameters : kept_pair list;
        (** each `module inner = elem;` in the body with the one that [result]
            has for it. They are not in [pairs], as their names are those of the
            argument, and not made by the application. *)
    by_functors_of_parameters : kept_pair list;
        (** Each module in the body that a functor of a parameter makes, with
            the one that the [result] has for it. In

            {v
            module use(c : Collections) { module ints = c::sorted(int_ord); }
            module u = use(coll);
            v}

            it is the `ints` of the body with `u::ints`, which `coll::sorted`
            makes. So the types of the second are those of
            `coll::sorted(int_ord)`. *)
    shown : kept_pair list;
        (** [pairs] and [by_functors_of_parameters] without the names that a
            module hides (see {!whole}): the `ints` of the body has only what
            the module type `Collections` says of `sorted`, and so has `u::ints`
        *)
    applied_again : application list;
        (** the applications that make those: `coll::sorted(int_ord)` *)
    at : Source.Span.t;  (** the whole of `cell(int_ord)` *)
  }
  (** What `module a = cell(int_ord);` makes. In [result], each function and
      variable has a symbol of its own, and each type has that of the functor
      with its arguments (see [Symbol.Application]). *)

  type in_module = { takes : taken iarray; around : around }
  (** The module in which the body of a functor names one of a parameter, and
      the parameters that the functor has there:

      {v
      module type Any { type Key; }
      module type Makes {
          module outer(elem : Any) : {
              module inner(other : Any<Key = elem::Key>) : Any;
          };
      }
      module use(m : Makes, k : Any) {
          module a = m::outer(k);
          module pick = a::inner;
      }
      v}

      The `other` of `a::inner` has the `Key` of `k`, and that of
      `m::outer::inner` the one of `elem`. *)

  type shown_functor = {
    of_parameter : applicable;  (** `c::sorted` *)
    in_module : in_module option;
        (** for one that the body names in a module, as `a::inner` *)
    in_result : applicable;  (** `u::pick` *)
    made_by : application;  (** `coll::sorted(elem)` *)
    inside : shown_functor list;
        (** the functors that are declared in what `c::sorted` makes *)
  }
  (** What a name for a functor of a parameter is in an application:

      {v
      module use(c : Collections) { module pick = c::sorted; }
      module u = use(coll);
      v}

      `u::pick` is a functor of its own, whose parameter `elem` is as in
      `Collections`. An application of it has the types of `coll::sorted`, but
      only the names that `Collections` says. *)

  type defined_by_another = {
    functor_id : Symbol.Application.functor_;  (** `max` *)
    path : string list;
        (** where it is in the module that has it, as [[ "sorted" ]], or [[]] if
            the interface itself declares it *)
    within : t option;
        (** that module, if a module type declares the functor: `c` for
            `c::sorted`. The functor can use what is in there. *)
    is_sealed : bool;
        (** Whether its types are its own in this file too, as after `module c :
            Collections = coll;`. For what the `.clmi` declares, as `max`, they
            are those of the definition. *)
    definition : functor_definition;
        (** Its [declared] is what is declared that `max` makes, and its [shown]
            is the [result] of the [application]. It has no [arguments], as
            `max` has no parameters of its own but those that are declared. *)
    application : application;  (** `impl::max(elem)` *)
  }
  (** That a functor which an interface or a module type declares is another
      one:

      {v
      lib.clmi    module max(elem : Ord) : MaxOf<Key = elem::Key>;
      lib.clm     module max = impl::max;
      v}

      For those who apply `lib::max`, this is the same as a body that applies
      `impl::max` to the parameters, and has everything from that:

      {v
      module max(elem : Ord) {
          module made = impl::max(elem);
          type Key = made::Key;
          Key max(Key a, Key b) { return made::max(a, b); }
      }
      v}

      In `lib.clm` itself, the name `max` is `impl::max`.

      So it is with `module c : Collections = coll;`, where `c::sorted` is
      `coll::sorted`. *)

  type functor_ = {
    syntax : Ast.module_decl;
    functor_id : Symbol.Application.functor_;  (** which one it is *)
    parameters : parameter list;  (** without those that were reported *)
    ascription : ascription option;
    seen_by_ascription : t;
        (** the names that its module type sees: the parameters, and around them
            the file *)
    body : body option;  (** [None] in a `.clmi` *)
    defines : functor_definition option;
        (** for one that the `.clmi` declares, if it has the names that are
            asked for. It is [None] for any other. *)
    given_functors : defined_by_another list;
        (** What each functor in its parameters is in those of the `.clmi`, if
            it [defines] one. For

            {v
            // coll.clmi
            module use(c : Collections) : S;

            // coll.clm
            module use(given : Collections) { ... }
            v}

            it is that `given::sorted` is `c::sorted(elem)`. *)
  }
  (** A functor as it is written:

      {v
      module cell(elem : Ord) {     the names of the body: Cell
          type Cell = elem::Key*;     around it, the parameters: elem
      }                                 around them, the file: Ord and cell
      v} *)

  val empty : Symbol.Module_id.t -> t
  (** [empty id] is the module [id], with nothing declared in it. *)

  val id : t -> Symbol.Module_id.t
  (** Of the file it is from. *)

  val owner : t -> Symbol.Owner.t
  (** [owner m] is what the names that [m] declares belong to. For the `a` of
      `module a = cell(int_ord);` it is [Module [ "a" ]]. *)

  val pp_name : Format.formatter -> t -> unit
  (** [pp_name ppf m] writes the name of [m] for people: that of its file, or
      its own for one that is in a file. A module that a module type declares
      has no name of its own, so it gets that of the file too. *)

  val header_files : t -> Symbol.Header_id.t list
  (** [header_files m] is the headers that [m] was made from if it is a module
      of C's, and none for any other. *)

  (** {1 What a module declares}

      These look at one name in what a module declares itself. What a `using` in
      it names is not found. *)

  val find : string -> t -> entity entry option
  (** [find name m] is the function, variable, type or constant [name] in [m].
      It is [Unknown] for a name that [m] does not have if it could have any
      name, as `module m = #include "missing";` that the interface declares. So
      are {!find_module} and {!find_module_type}. *)

  val known_entities : t -> (string * entity) list
  (** [known_entities m] is each function, variable, type and constant of [m]
      with the name that it has there, in the order of the names, without those
      that have been reported. The name is not always that of the symbol: after
      `#define COUNTER counter` in a C header, `COUNTER` and `counter` are two
      names of the one symbol `counter`. *)

  val entities : t -> entity list
  (** [entities m] is the entities of {!known_entities}, without their names.
      One with two names is there twice. *)

  val find_module : loaded:Loaded.t -> string -> t -> module_ entry option
  (** [find_module ~loaded name m] is the module or functor [name] in [m], as
      `shape` after `module shape = #include "shape";`. For an alias it is the
      module itself. *)

  val deprecated_module : string -> t -> Attributes.mark option
  (** [deprecated_module name m] is what the `deprecated` says of the module or
      functor [name] in [m], as of `a` in `[[deprecated]] module a = b;`. It is
      [None] if [name] has no such attribute there. *)

  val deprecated_module_type : string -> t -> Attributes.mark option
  (** [deprecated_module_type name m] is as {!deprecated_module}, for the module
      type [name] in [m]. *)

  val find_module_type : string -> t -> t entry option
  (** [find_module_type name m] is what the module type [name] in [m] declares.
  *)

  val equal_module_types : t -> t -> bool
  (** [equal_module_types a b] is whether [a] and [b] are what one module type
      declares, which can have several names. Two that are written alike are
      different. *)

  (** Maps whose keys are module types, so that what is known of one can be
      found again without comparing it with each of the others. Two keys are one
      where {!equal_module_types} says so: one module type, by any of its names.
  *)
  module Module_type_map : sig
    type key := t
    type 'a t

    val empty : 'a t
    val add : key -> 'a -> 'a t -> 'a t
    val mem : key -> 'a t -> bool
    val find_opt : key -> 'a t -> 'a option
  end

  val same_module : module_ entry -> module_ entry -> bool
  (** [same_module a b] compares two modules. A file is one module wherever it
      is included. One that is given a module type is another one than the
      module that it is made from. What a functor of a parameter makes is the
      same module with what it hides and without. *)

  (** Maps whose keys are modules, so that what is known of one can be found
      again without comparing it with each of the others. Two keys are one where
      {!same_module} says so, by any alias. *)
  module Module_map : sig
    type key := t
    type 'a t

    val empty : 'a t
    val add : key -> 'a -> 'a t -> 'a t
    val find_opt : key -> 'a t -> 'a option
  end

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
      offset, with the functions under {!section-written}. *)

  val within : around:t -> t -> t
  (** [within ~around m] is the names in the module type [m] and those [around]
      it, as the declarations in it see them. A name in [m] hides the one
      around. [m] can also be the parameters of a functor. *)

  (** {1:written What a declaration made}

      `Interface`, `Resolve` and `Check` go through the syntax again. With these
      they find what this phase made of a node. Each takes the module of the
      file that the node is in, and is [None] for a node that made nothing, as
      one that was reported. *)

  val written_body : Ast.mt_body -> t -> t option
  (** [written_body node m] is what a module type that is written in braces
      declares. *)

  val written_refinement : Ast.mt_with -> t -> instantiated option
  (** [written_refinement node m] is the instance that `S<N = T>` makes, where
      [base] is `S`. *)

  val written_module_with_type :
    loaded:Loaded.t -> Ast.module_decl -> t -> module_with_type option
  (** [written_module_with_type ~loaded decl m] is the instance that `module m :
      S = a;` or `module m : S;` makes, or `module m = elem;` for a parameter
      `elem`. *)

  val written_definition :
    loaded:Loaded.t -> Ast.module_decl -> t -> defined_module option
  (** [written_definition ~loaded decl m] is for `module m = a;` in a `.clm`
      whose `.clmi` declares `m` by its module type. *)

  val written_module : Ast.module_decl -> seen:t -> t -> module_with_body option
  (** [written_module decl ~seen m] is the module that [decl] writes, as
      [module counter { ... }] does. [seen] is the names that it sees: those of
      the file, or of the body that [decl] is in. *)

  val bodies_of_file : Ast.decl list -> t -> body list
  (** [bodies_of_file decls m] is what is defined once in the file with [decls]:
      the file itself, and then the body of each module that is written in it,
      at any depth, in order. The bodies of functors are not there, as what they
      define is there once for each application. *)

  val bodies_of_functor : functor_ -> t -> body list
  (** [bodies_of_functor functor_ m] is the body of [functor_], if it has one,
      and then that of each module that is written in it, as for
      {!bodies_of_file}. What is in a functor in there is left out. *)

  val written_functor : Ast.module_decl -> seen:t -> t -> functor_ option
  (** [written_functor decl ~seen m] is the functor that [decl] declares, with
      its body, or in a `.clmi` or a module type without one. [seen] is the
      names that the declaration sees: those of the file, of the body that
      [decl] is in, or those {!within} its module type. *)

  val written_functors : Ast.decl list -> t -> functor_ list
  (** [written_functors decls m] is each functor that the file with [decls]
      declares, in order, also one in a module that is written there or in a
      module type. After one come those in its parameters, in its module type
      and in its body, at any depth. One that has been reported is not there,
      and neither is what is in it. *)

  type application_around = {
    application_id : Symbol.Application.t;
    made : Symbol.Instance_id.t;  (** the module that it makes *)
    arguments : argument list;
  }

  val applications_around : around option -> application_around list
  (** [applications_around application.around] is those that the functor of
      [application] got its names from, the innermost first. After

      {v
      module outer(elem : Ord) {
          module inner(other : Ord) {
              type Pair = struct { elem::Key first; other::Key second; };
          }
      }
      module a = outer(int_ord);
      module p = a::inner(long_ord);
      v}

      it is the one that makes `a`, for that of `p`. It is empty for a functor
      at the top of a file, and for `inner` in the body of `outer`. *)

  val written_application : Ast.me_apply -> t -> application option
  (** [written_application node m] is what the application [node] makes. *)

  val applications : t -> application list
  (** [applications m] is every application that the file of [m] writes, in
      order. *)

  val defined_by_others : t -> defined_by_another list
  (** [defined_by_others m] is each functor that the file of [m] defines as
      another one, in the order in which the interface declares them. *)

  val module_names : t -> string list
  (** [module_names m] is the name of each module and functor that [m] declares,
      also of an alias, without those that were reported. *)

  val known_module_types : t -> (string * t) list
  (** [known_module_types m] is each module type that [m] declares with the
      names that it has there, without those that were reported. *)

  val given_functors : application -> defined_by_another list
  (** [given_functors application] is what each functor of the parameters is in
      [application], as if it was defined as the one of the argument. After
      `module u = use(coll);`, for a `module use(c : Collections)`, `c::sorted`
      is `coll::sorted(elem)`, where `elem` is the parameter of `c::sorted`. It
      is empty for one of [applied_again], as this is only needed for the code
      that is made. *)

  val shown_functors : application -> shown_functor list
  (** [shown_functors application] is each functor that the result has for one
      of a parameter. *)

  val is_made_with : t -> Symbol.t -> bool
  (** [is_made_with result symbol] is whether [symbol] was made for the module
      [result], and is not one that this only has a name for. A functor that
      makes `module sub : Any;` for its user can have `module sub = int_ord;`.
  *)

  type hidden = {
    hidden_name : string;  (** with its path in the module: `inner::next` *)
    says : Attributes.mark;
  }
  (** A name that a module has as `deprecated`, and its module type does not. *)

  val hidden_deprecations : paired list -> hidden list
  (** [hidden_deprecations pairs] is each name that [declared] of one of [pairs]
      has without the attribute, and [other] with it: a function, a variable, a
      type, a constant, a module or a functor. *)

  val pairs_at : loaded:Loaded.t -> kept_pair list -> paired list
  (** [pairs_at ~loaded pairs] is [pairs] with the modules that they name. *)

  val pair_with : loaded:Loaded.t -> t -> t -> paired list
  (** [pair_with ~loaded declared other] is the module type [declared] with
      [other], a module that has it or an instance of it. After them come the
      modules that [declared] has by their type, each with the one of its name
      in [other]:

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

  val pair_instance : loaded:Loaded.t -> t -> t -> paired list
  (** [pair_instance ~loaded base result] is [base] with [result], an instance
      of it, and the modules in them, as {!pair_with}. In a parameter of a
      functor, `module again = order;` is a module of its own, so it is there
      too. *)

  val pair_module_types : loaded:Loaded.t -> paired list -> paired list list
  (** [pair_module_types ~loaded pairs] is a list for each module type that is
      declared in one of [pairs], and that the two do not share. It pairs what
      the [declared] module calls it with what the [other] does, as
      {!pair_with}.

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

  val paired_functors : loaded:Loaded.t -> paired -> paired_functor list
  (** [paired_functors ~loaded pair] is each functor that the module type in
      [pair] declares, with the one of its name in the other module. A name that
      is no functor there is left out. *)

  val parameter_name : t -> string
  (** [parameter_name parameter] is `elem` for the parameter `elem : Ord`. *)

  val pair_parameters : loaded:Loaded.t -> paired_functor -> paired list
  (** [pair_parameters ~loaded functors] is the part of {!pair_functor} for the
      parameters. *)

  val pair_functor : loaded:Loaded.t -> paired_functor -> paired list
  (** [pair_functor ~loaded functors] is what the two have inside:

      {v
      module type Collections {
          module sorted(elem : Ord) : SetOf<Key = elem::Key>;
      }
      module c : Collections = coll;

      [sorted; elem]    the parameter in Collections    the one in coll
      [sorted]          what the first makes            what the second makes
      v}

      The two must have the same number of parameters. These are paired by their
      order, as each functor has names of its own for them. One whose module
      type was reported is left out. *)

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

  val instance_id : t -> Symbol.Instance_id.t option
  (** [instance_id m] says which instance of a module type [m] is, as the `s` of
      `module s : S = a;` or a parameter of a functor. It is [None] for a file
      and for a module type that is written in braces. *)

  val made_by_application : t -> Symbol.Application.t option
  (** [made_by_application m] is the application that makes [m] or the module
      that [m] is in: `sorted(int_ord)` for `a::keys`, where

      {v
      module map(elem : Ord) { module keys = sorted(elem); }
      module a = map(int_ord);
      v} *)

  val next_index : t -> int
  (** [next_index m] is the first index that no symbol of the top level of [m]
      has. `Resolve` numbers the locals from there. *)

  val aliased : loaded:Loaded.t -> t -> t
  (** [aliased ~loaded m] is the module that [m] is another name for, or [m]
      itself.

      {v
      module type Holds {
          module order : Any;
          module again = order;
          module outside = shape;
      }
      v}

      `again` is `order`, and `outside` is `shape`. Each has a [t] of its own in
      the module type, as `again` is another module than `order` in a parameter
      that has the module type, and so is an alias of `outside`. *)
end

module type S = sig
  include module type of struct
    include Representation
  end

  include
    Reading
      with type t := t
       and type 'a place := 'a place
       and type around := around
       and type taken := taken
       and type applicable := applicable
       and type module_ := module_
       and type instantiated := instantiated
       and type module_with_type := module_with_type
       and type defined_module := defined_module
       and type parameter := parameter
       and type argument := argument
       and type ascription := ascription
       and type functor_definition := functor_definition
       and type body := body
       and type module_with_body := module_with_body
       and type kept_pair := kept_pair
       and type paired := paired
       and type application_around := application_around
       and type paired_functor := paired_functor
       and type application := application
       and type in_module := in_module
       and type shown_functor := shown_functor
       and type defined_by_another := defined_by_another
       and type functor_ := functor_

  val owner_in_functor : Symbol.Application.functor_ -> Symbol.Owner.t
  (** [owner_in_functor functor_] is what the names belong to that the body or
      the module type of [functor_] declares. *)

  val nothing_used : used
  (** What a file with no `using` brings in. *)

  val place : loaded:Loaded.t -> t -> t place
  (** [place ~loaded m] is how [m] is kept in another module: as [File] or
      [Headers] if it is what [loaded] has for its id or its headers, and
      otherwise as it is. So [Loaded.at] gives back [m] itself. A file of which
      a module type shows only a part, or a `.clm` whose `.clmi` is in [loaded],
      is not a [File]. *)

  val entry_at : loaded:Loaded.t -> module_ place entry -> module_ entry
  (** [entry_at ~loaded entry] is what an entry of [modules] stands for. *)

  val place_entry : loaded:Loaded.t -> module_ entry -> module_ place entry
  (** [place_entry ~loaded entry] is how [entry] is kept in [modules], as
      {!place} says. *)

  val place_pairs : loaded:Loaded.t -> paired list -> kept_pair list

  val application :
    loaded:Loaded.t ->
    Symbol.Application.t ->
    contents:t ->
    around:around option ->
    arguments:argument list ->
    result:t ->
    applied_again:application list ->
    shown_functors:shown_functor list ->
    given_functors:defined_by_another list ->
    at:Source.Span.t ->
    application
  (** [application ~loaded id ~contents ~around ~arguments ~result
       ~applied_again ~shown_functors ~given_functors ~at] is what applying a
      functor that makes [contents] to [arguments] gives, where [result],
      [applied_again] and [shown_functors] are what [Instance.apply] has made
      for it. *)

  val with_hidden : t -> t
  (** [with_hidden m] is [m] with what it hides, or [m] itself if it hides
      nothing. See `whole` in {!Representation}. *)

  (** {1 Whether two names stand for one thing}

      A `using` can give a name twice if it is the same thing both times. What
      has been reported is the same as anything, so that it is not reported
      again. *)

  val entity_of_another_file :
    Symbol.Module_id.t -> entity entry -> entity entry -> entity entry
  (** [entity_of_another_file module_id a b] is [a] or [b], which are the same
      entity. It is [b] if that is of a C header that another file than
      [module_id] includes, and otherwise [a]. After `using h::counter;` and
      `using lib::h::counter;`, in any order, `counter` is the one of `lib`, for
      which {!Symbol.include_by} matters. *)

  val module_of_another_file :
    Symbol.Module_id.t -> module_ entry -> module_ entry -> module_ entry
  (** [module_of_another_file module_id a b] is [a] or [b], which are the same
      module. It is [b] if that is a C header that another file than [module_id]
      includes, and otherwise [a]. *)

  val same_entity : entity entry -> entity entry -> bool
  (** [same_entity a b] compares two functions, variables, types or constants by
      their symbols, and two typedefs or tags of C headers by the types that
      they stand for (see {!sameness}). *)

  (** Which module or module type a value is, as {!same_declaration} compares
      them, for a map. *)
  module Module_key : sig
    type module_ := t
    type t

    val of_module : module_ -> t
    val compare : t -> t -> int
  end

  val same_declaration : t -> t -> bool
  (** [same_declaration a b] is whether [a] and [b] are of one file, one pair of
      braces or one instance. They are compared by that, and never as values: a
      module that was read from an interface artifact is a copy of its own. An
      alias of a module in a module type is not the same here, as in

      {v
      module type Holds {
          module order : Any;
          module again = order;      another declaration than `order`
      }
      v}

      {!same_module} and {!equal_module_types} take an alias for what it stands
      for. *)

  val same_module_type : t entry -> t entry -> bool
  (** [same_module_type a b] is whether both are names for one module type that
      is written once. Two that only declare the same are different here. *)
end
