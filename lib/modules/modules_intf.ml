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
  module Applied_in_own_body = Applied_in_own_body
  module Functor_steps = Functor_steps
  module Storage_classes = Storage_classes

  include module type of struct
    include Module_contents_intf.Types
  end

  include Module_contents_intf.Reading

  include
    Path_lookup_intf.Public
      with type t := t
       and type module_ := module_
       and type loaded := Loaded.t

  (** {1 For the phases that come next} *)

  val constant_without_value : Source.Span.t -> Source.Diagnostic.t
  (** [constant_without_value span] is the error for the `constexpr int N;` at
      [span], which has no value. [Check] reports it in a function. *)

  val abstract_type_in_module : Source.Span.t -> Source.Diagnostic.t
  (** [abstract_type_in_module span] is the error for a `type N;` that is
      neither in an interface nor in a module type. *)

  val defined_as_itself : string -> Source.Span.t -> Source.Diagnostic.t
  (** [defined_as_itself name span] is the error for `module s = b::t;`, at
      `b::t`, if that is `s` itself. [name] is `s`, or `s::inner` for a module
      in it. `Mono` finds a circle that goes through other files. *)

  val hides_deprecated : Source.Span.t -> hidden -> Source.Diagnostic.t
  (** [hides_deprecated span hidden] is the warning for a module at [span] that
      is given a module type which does not say that [hidden] is deprecated:

      {v warning: the module type hides that `next` is deprecated v} *)

  val as_argument : t -> Symbol.Application.argument
  (** [as_argument m] is the module [m] as the argument of a functor, which
      `Interface` has to know where a `.clm` defines a module of its `.clmi`. *)

  val arguments_of_parameters :
    loaded:Loaded.t ->
    argument list ->
    Symbol.Application.argument Symbol.Instance_id.Map.t
  (** [arguments_of_parameters ~loaded arguments] is which argument each
      parameter has, and each module in one, by the instance of the parameter:
      `int_ord` for the `elem` of `cell(int_ord)`. *)

  type included_module = {
    name : module_name;
    at : Source.Span.t;  (** the `#include "name"` *)
  }

  val applies_functor : Ast.decl -> bool
  (** [applies_functor decl] is whether [decl] applies a functor, as `module a =
      cell(int_ord);` does, or is a module with such a declaration in its body.
      It is not so for the body of a functor, which makes nothing until that is
      applied. `clam` asks this of the declarations of a file to know which
      files `clamc` makes. *)

  val included_modules : Ast.decl -> included_module list
  (** [included_modules decl] is each `module m = #include "name";` in [decl],
      also inside a module type. C headers are left out. `clam` finds the files
      of a program with it. *)

  (** {1 Reading a module} *)

  val of_headers :
    files:Symbol.Header_id.t list ->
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

  (** What an `#include` gives. *)
  type found_module =
    | File_module of { module_id : Symbol.Module_id.t; loaded : Loaded.t }
        (** `#include "shape"`: the module [module_id], which is in [loaded]
            with all that was read so far. So [loaded] has each file of the
            {!Loaded.t} that an earlier `#include` gave. *)
    | C_module of { files : Symbol.Header_id.t list; loaded : Loaded.t }
        (** `#include "<stdio.h>"`: the C headers [files], which [loaded] has
            for the file being read ({!Loaded.add_headers}), with all that was
            read so far *)

  type include_ := file -> found_module included
  (** The module that an `#include` denotes in the file being read. The driver
      gives this function, as it is what reads files. *)

  (** A name outside of functions that `Modules` notes, for an editor, with what
      it stands for:

      {v
      int area(Point corner);          area    Declares
      module a = coll::cell(ints);     a       Declares_module
                                       coll, cell and ints   Module_path
      module cell(elem : Ord) { }      cell and elem   Declares_module
      module type Ord { type Key; }    Ord     Declares_module_type
      using module shape;              shape   Module_path
      module s : Ord<Key = int>;       Ord     Module_type_path
                                       Key     Refines
      v} *)
  type noted_name =
    | Declares of { span : Source.Span.t; entity : entity }
        (** a name that declares a function, a variable, a type or an
            enumerator, as the `area` of `int area(Point corner);` *)
    | Declares_module of {
        span : Source.Span.t;
        name : string;
        module_ : module_;
        owner : Symbol.Owner.t;
            (** of what the declarations beside it declare: [Module_type] in the
                braces of a module type *)
        naming : naming;
        bound_in : t;
            (** the module that has the name among its names: the file, the body
                of a module or a functor, the parameters of a functor, or the
                braces of a module type. A path that finds the name finds it
                there ({!looked_up}), so the two are one binding. *)
      }
        (** a name that declares a module or a functor, and what the name stands
            for from there on: the `a` of `module a = coll::cell(ints);`, of
            `module a { }`, of `module a : Ord;`, of `module a = b;`, whose
            module is `b`, the `f` and the parameter `a` of
            [module f(a : Ord) { }], the `f` of `module f(a : Ord) : Ord;` in a
            [.clmi] or a module type, and the `g` of `module g = f;`, whose
            functor is `f`. For a [Defines_declared] it is not what the name
            stands for, but what it defines: the functor `again` of the [.clmi]
            for `module again = cell;` in the [.clm]. *)
    | Declares_module_type of {
        span : Source.Span.t;
        name : string;
        declares : t;
        owner : Symbol.Owner.t;
            (** of what the declarations beside it declare, as for a module *)
        naming : naming;
        bound_in : t;  (** as for a module *)
      }
        (** a name that declares a module type, with what it declares: the `Ord`
            of `module type Ord { type Key; }`, and the `Ints` of
            `module type Ints = Ord;`, which declares what `Ord` does *)
    | Refines of { span : Source.Span.t; symbol : Symbol.t }
        (** the `Key` of `Ord<Key = int>`, with what `Key` is in `Ord`: the
            abstract type that it gives a definition, or what a wrong refinement
            names, as the function of `Ord<compare = int>` *)
    | Module_path of module_ looked_up
        (** the path of a module or a functor: `coll::cell` and `ints` in
            `module a = coll::cell(ints);`, `b` in `module c = b;`, `shape` in
            `using module shape;` and in `using shape::Point;` *)
    | Module_type_path of t looked_up
        (** the path of a module type, with what it declares: `Ord` in `module s
            : Ord;`, in [module cell(elem : Ord) { }] and in `module type Ints =
            Ord<Key = int>;` *)
    | Brings_in of brought_in
        (** a name of a `using`, as a path of one name in the module of the
            `using`: `Point` in `using shape::{Point};` *)

  (** What a name of a `using` brings in. *)
  and brought_in =
    | Entity_named of entity looked_up
    | Module_named of module_ looked_up
    | Module_type_named of t looked_up

  (** Whether a declaration makes what its name stands for, gives another name
      to what is made elsewhere, or defines what the interface declares by
      another name. *)
  and naming =
    | Made_here
        (** `module a { }`, `module a : Ord = b;`, `module a = cell(ints);`, a
            parameter, [module own = elem;] for a parameter `elem`, which is a
            module of its own, a functor, as [module f(a : Ord) { }], and
            `module type Ord { type Key; }` *)
    | Alias
        (** `module c = b;`, `module g = f;` for a functor `f`,
            [module shape = #include "shape";] and `module type Again = Ord;` *)
    | Defines_declared
        (** `module again = cell;` in a [.clm] whose [.clmi] declares `module
            again(elem : Any) : Any;`, `module s = shape;` for a `module s :
            Shape;` there, and `module t = one;` in a body whose module type
            declares `t`. The name is noted with what is declared, which it
            defines. *)

  type read = {
    module_ : t;
    noted_names : noted_name list;
        (** in no order. Each name that declares a function, a variable, a type
            or an enumerator is there. Those in the braces of a module type, in
            the body of a module or a functor, and in the module type of a
            parameter are there too. A function that is declared and then
            defined is there twice, with one symbol, and so is a name of the
            [.clmi] that the [.clm] declares again, with the symbol of the
            [.clmi]. A name that is declared twice wrongly, which is reported,
            declares the symbol of the first. Each name that declares a module,
            a functor or a module type is there, if the declaration is accepted
            and what it names is known. Each path of a module or a module type
            is there as it was looked up, if a name in it was found, and each
            name that a refinement gives, if its module type has it. A path in a
            declaration that is rejected before its paths are looked up is not.
            A compile pays a cons and a block of two fields for each name of a
            symbol, a cons and a block of five for each name of a module, a
            functor or a module type, and a cons and a block of one field for
            each path, around the lookup that it made anyway. Only an editor
            reads them, and the warnings for what is `deprecated`. *)
    diagnostics : Source.Diagnostic.t list;
  }
  (** What a file declares, where it declares it, and what there is to report.
  *)

  val of_interface :
    Symbol.Module_id.t ->
    loaded:Loaded.t ->
    include_:include_ ->
    Ast.file ->
    read
  (** [of_interface id ~loaded ~include_ file] is what [file], the `.clmi` of
      the module [id], declares, and what there is to report. [loaded] is the
      files that were read before. *)

  val of_implementation :
    Symbol.Module_id.t ->
    interface:t option ->
    loaded:Loaded.t ->
    include_:include_ ->
    Ast.file ->
    read
  (** [of_implementation id ~interface ~loaded ~include_ file] is what [file],
      the `.clm` of the module [id], declares, together with what its
      [interface] does. [loaded] has each file that the [interface] reaches.
      Function bodies are not read. The names in [noted_names] are only those of
      [file].

      It reports what the interface declares and nothing defines:

      {v
      error: missing definition of `h`, a function that the module's interface
      declares
      v} *)
end
