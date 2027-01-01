(** What a name stands for. A symbol is one definition: a function, a variable,
    a type, a constant, a parameter or a local. Two uses of a name mean the same
    thing if their symbols are equal, however they are spelled.

    {1 Two functions with one name}

    This is a program of two modules, each with a function `area`:

    {v
    shape.clmi    type Point = struct { int x; int y; };
                  int area(Point corner);

    main.clm      module shape = #include "shape";

                  int area(int side) {
                      return side * side;
                  }

                  int main() {
                      shape::Point corner = { 3, 4 };
                      return shape::area(corner) + area(2);
                  }
    v}

    A symbol is the module that holds the definition and an index in it. [pp]
    writes the index after the name:

    {v
    module    symbols
    -------   ----------------------------------
    shape     Point#0  area#1
    main      area#0   main#1   side#2  corner#3
              ------ top level  ------ locals
    v}

    In the last line, `shape::area` is [area#1] of `shape` and `area` is
    [area#0] of `main`. The text `area` is in both only for messages. `side` and
    the other locals are numbered after the top level, so no two definitions of
    a module have one index.

    A declaration of a C header has no index. It is in the one module of C, and
    is known by a {!C_key}, as [Linked "printf"]: which imports there are, and
    in which order they are read, does not change it.

    {1 The other ids}

    Four kinds of thing have an id here, and each answers another question:

    {v
    Module_id      which file module       main, shape
    Symbol         which definition        the area of shape
    Body_id        which struct or enum    the struct { int x; int y; } in shape
    Instance_id    which use of a          the Ord<Key = int> that main made
                   module type
    v}

    A type needs both a symbol and a body. After `type Pixel = Point;` there are
    two symbols, [Pixel] and [Point], and one body, so they are the same type.

    A symbol and a body also have an {!Owner}: whether they are from the top
    level of the file, from a module type in it, or from a module that was given
    a module type. It says where something is from and not what it is, so it is
    not an id, and two symbols are compared without it.

    What is in the body of a functor is written once, and stands for several
    things. Two more parts of a symbol say which, and are compared too:

    {v
    a type                      another for other arguments    {!Application}
    a function or a variable    another in each module that    {!Instance_id}
                                the functor makes
    v} *)

module Module_id = Module_id
module Instance_id = Instance_id
module Body_id = Body_id
module Owner = Owner
module Header_id = Header_id
module Named_file = Named_file
module Application = Application
module C_key = C_key

type t

val make : ?owner:Owner.t -> Module_id.t -> index:int -> string -> t
(** [make ?owner module_id ~index name] is the definition with this [index] in
    [module_id]. No other definition of [module_id] can have the same index,
    also if it has another [owner], as neither [owner] nor [name] is looked at
    when two symbols are compared. [owner] is [In_file []] if it is left out. *)

val in_function : Module_id.t -> Body_id.origin -> index:int -> string -> t
(** [in_function module_id origin ~index name] is a parameter, a variable, a
    type or an enumerator of a function in the file [origin] of [module_id]. No
    other name in a function of that file can have the same index. One of the
    other file can, as each file is resolved by itself:

    {v
    // table.clmi
    constexpr int rows(int n) { int twice = n * 2; return twice; }

    // table.clm
    int columns(int n) { int next = n + 1; return next; }
    v}

    `twice` and `next` are never equal, also with one index. Neither is equal to
    a symbol that {!make} gives. *)

val of_c : C_key.t -> string -> t
(** [of_c key name] is the declaration of a C header with this [key], in
    {!Module_id.c}. It is the same in every check that reads it, whatever was
    read before it, and it is equal to the one of an equal [key] only. *)

val instantiate : t -> Instance_id.t -> owner:Owner.t -> t
(** [instantiate t instance ~owner] is what [t], a function or a variable that
    the body of a functor defines, is in [instance], a module that the functor
    makes. It belongs to [owner] in the module with the application:

    {v
    module cell(elem : Ord) { int checks = 0; }
    module a = cell(int_ord);              a::checks
    module b = cell(int_ord);              b::checks, another variable
    v}

    It is equal only to the one of the same [t] and [instance]. So whoever knows
    these two can name the variable, also where the module type of the functor
    does not list it. *)

val apply : t -> Application.t -> t
(** [apply t application] is what [t], a type or an enumerator in the body of a
    functor, is in a module that [application] makes. It has the module and the
    index of [t], and is equal to the one of the same application in any other
    file. If [t] is of an application already, that is replaced. *)

val application : t -> Application.t option
(** [application t] is the application that [t] is from, if {!apply} made it. *)

val unapply : t -> (Application.t * t) option
(** [unapply t] is the application that [t] is from, with the type or enumerator
    in the body of the functor that {!apply} was given. It is [None] if [t] is
    of no application. *)

val module_id : t -> Module_id.t
(** [module_id t] is the module that holds the definition, which is not always
    the one that uses it. *)

val owner : t -> Owner.t
(** [owner t] is what the definition is in, inside its module. For the [Key] of
    [module type Ord { type Key; }] it is [Module_type]. *)

val include_by : t -> Module_id.t -> t
(** [include_by t module_id] is [t], a name of a C header, as the `#include` in
    [module_id] gives it. It is equal to [t]: the headers say one thing in every
    file. But each C file has its own copy of what they define as `static`, so
    it has to be known which file a path leads to:

    {v
    // lib.clm
    module h = #include "counter.h";

    // main.clm
    module h = #include "counter.h";
    module lib = #include "lib";

    h::counter          included by `main`
    lib::h::counter     included by `lib`, and equal to the other
    v} *)

val included_by : t -> Module_id.t option
(** [included_by t] is the file that {!include_by} was given, and [None] for
    what is not from a header. An alias, a `using` and a module that is defined
    as the header all keep it. *)

val index : t -> int option
(** [index t] is its index in the module, for text that tells two definitions
    with one name apart. It is [None] for a declaration of a C header, which
    {!of_c} makes with a key instead. *)

val name : t -> string
(** [name t] is the name as it was written, for messages. *)

val equal : t -> t -> bool
val compare : t -> t -> int

val pp : Format.formatter -> t -> unit
(** [pp ppf t] writes the name and the index, as [add#0], or only the name for a
    declaration of a C header. The module is left out. *)

type symbol := t

(** New symbols of a module, for what the compiler makes: the elements of
    [int[] all = { 4, 5 };] are an array that no name in the source stands for.
*)
module Supply : sig
  type t

  val create : Module_id.t -> next_index:int -> t
  (** [create module_id ~next_index] is for the module [module_id], in which no
      definition has the index [next_index] or one after it. *)

  val make : t -> string -> symbol
  (** [make supply name] is a definition of the file that is no other one. *)
end

module Map : Map.S with type key = t
module Set : Set.S with type elt = t
