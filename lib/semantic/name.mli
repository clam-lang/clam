(** Finds the names in a checked file, and what each stands for: the name at an
    offset, or every name spelled one way. See [docs/internals/semantic.md].

    Take the offset of `sum` in this file, where `shape` is a module with
    [type Point = struct { int x; int y; };] and `int sum(Point* p);`:

    {v
    module shape = #include "shape";

    int area(shape::Point* p) {
        auto copy = *p;
        return shape::sum(p) + copy.x;
    }
    v}

    This is how the offset becomes a symbol:

    {v
      offset 100 of the text
             |   Cst.Node.token_at_offset
             v
      the token `sum`
             |   did a phase note a name there?         yes: `Resolve`, when
             |   (Named.at, in the table of the file)   it looked up
             |                                          `shape::sum`
             v
      Symbol `sum` of the module `shape`
    v}

    Other places in the file give:

    {v
    the offset on           the referent
    ----------------------  ---------------------------------------------
    copy, on either line    Symbol of the variable
    shape, in shape::sum    Module shape
    shape, in module shape  Module shape, which `Modules` noted there
    #include, or "shape"    Module shape: each word of a declaration of a
                            module but its paths, its body and its module
                            type stands for what its name was noted as
    int_ord, in             Module int_ord, and not what the declaration
      cell(int_ord)         makes
    Ord, in                 Module type Ord, and not the module `s`
      module s : Ord = a;
    Key, in Ord<Key = int>  Symbol of the `Key` of `Ord`
    x, in copy.x            Member x of the struct `shape::Point`, which
                            the check found from the type of `copy`
    return                  nothing
    v}

    A name in a functor is looked up in its body, and then in its parameters,
    before the file. So in [module cell(elem : Ord) { type Cell = elem::Key*; }]
    the offset of `elem` gives the parameter, also if the file has a module
    `elem`. *)

type t = {
  span : Source.Span.t;
  referent : Named.referent;
  site : Named.site;
      (** whether the name declares [referent], as the phases noted it. A word
          of a declaration of a module that is no name of it, as `#include` in
          [module shape = #include "shape";], uses the module. *)
  bound_in : Modules.t option;
      (** the module that has the name among its names, for a name of a module,
          a functor or a module type ({!Named.name}) *)
}
(** A name in the text, what it stands for, and whether it declares that. *)

val at : Driver.analysis -> Source.Offset.t -> t list
(** [at analysis offset] is the name at [offset] in the root of [analysis], and
    else the name that ends at [offset], once for each thing that it stands for.
    That is one but for a name of a `using` that brings in several things:
    `inner` in `using lib::inner;`, where `lib` has [int inner = 3;] and
    [module inner { int depth = 1; }], is the variable and the module. So the
    offset just after a word gives that word, which is where an editor has its
    cursor after a word that was just typed. A name that ends at [offset] comes
    before a word at [offset] that is no name: in `module s : Ord;`, the `;`
    stands for `s`, and its offset gives `Ord`.

    It is empty where there is no name, or one that could not be resolved. A
    member is found only where the check found it, so not in a function that has
    an error before it. *)

val word_at : Driver.analysis -> Source.Offset.t -> string option
(** [word_at analysis offset] is the name that {!at} finds at [offset], as it is
    spelled: `sum` in `shape::sum`. It is [None] where {!at} is empty, and where
    [offset] is on a word that is no name, as `#include` in
    [module shape = #include "shape";], though that stands for `shape`. *)

val spelled : Driver.analysis -> string -> t list
(** [spelled analysis word] is each name in the root of [analysis] that is
    spelled [word], with what it stands for, in the order of the text. A name
    that stands for nothing, as `missing` in `return missing;` where nothing
    declares `missing`, is left out, and one that stands for several things is
    there once for each, as for {!at}. *)

type spelled_name = {
  word : string;
      (** the name as it is spelled, without the backslashes and newlines that
          splice its lines: `sum` *)
  name : t;
}
(** A name, and how it is spelled. *)

val all : Driver.analysis -> spelled_name list
(** [all analysis] is each name in the root of [analysis], with what it stands
    for and how it is spelled, in the order of the text. As for {!spelled}, a
    name that stands for nothing is left out, and so is a word that is no name,
    as `#include` in [module shape = #include "shape";]. Each token is looked at
    once, from the declarations around it ({!at}), so the cost grows as the file
    does and not faster. *)
