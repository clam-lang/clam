(** Finds what the cursor of an editor is on.

    Take the cursor on `sum` in this file, where `shape` is a module with
    [type Point = struct { int x; int y; };] and `int sum(Point* p);`:

    {v
    module shape = #include "shape";

    int area(shape::Point* p) {
        auto copy = *p;
        return shape::sum(p) + copy.x;
    }
    v}

    The editor sends a line and a column, from 0. This is how they become a
    symbol, and then what the editor shows:

    {v
      line 4, character 18
             |   Text_pos.offset
             v
      offset 100 of the text
             |   Cst.Node.token_at_offset
             v
      the token `sum`
             |   is it the name in a declaration?       no
             |   is it in a path?                       yes: `shape::sum`
             |       is it before the last name?        no, so not a module
             |       what does `Resolve` say of it?     the function `sum`
             v
      Symbol `sum` of the module `shape`
             |
             +--> Hover:       int sum(Point* )
             +--> Definition:  shape.clm, line 1
    v}

    Other places in the file give:

    {v
    the cursor on           the subject
    ----------------------  ---------------------------------------------
    copy, on either line    Symbol of the variable
    shape, in shape::sum    Module shape
    #include, or "shape"    Module shape: a whole declaration of a module
                            stands for it
    int_ord, in             Module int_ord, and not what the declaration
      cell(int_ord)         makes
    Ord, in                 Module type Ord, and not the module `s`
      module s : Ord = a;
    Key, in Ord<Key = int>  Symbol of the `Key` of `Ord`
    x, in copy.x            nothing: which `x` it is needs the type of
                            `copy`
    return                  nothing
    v}

    A name in a functor is looked up in its body, and then in its parameters,
    before the file. So in [module cell(elem : Ord) { type Cell = elem::Key*; }]
    the cursor on `elem` gives the parameter, also if the file has a module
    `elem`. *)

(** What a name stands for. *)
type subject =
  | Symbol of Symbol.t
  | Module of { name : string; module_ : Modules.t }
      (** the `inner` of `module inner : Any;`, by the [name] that the program
          has there: a module in a module type has no other *)
  | Functor of Symbol.Application.functor_
      (** where it is applied, or gets another name: the `cell` of `module b =
          coll::cell(int_ord);` *)
  | Module_type of { name : string; declares : Modules.t }
      (** the `Ord` of `module s : Ord = a;`, by the last [name] of its path *)

type t = {
  span : Source.Span.t;  (** the word that the cursor is on *)
  subject : subject;
}

val at : Driver.analysis -> int -> t option
(** [at analysis offset] is the name at [offset] in the root of [analysis], or
    the one that ends there, as an editor has the cursor behind a word that was
    just typed.

    It is [None] where there is no name, or one that could not be resolved.
    Members and cases are not found, as their names need types. *)

val occurrences : Driver.analysis -> int -> Source.Span.t list
(** [occurrences analysis offset] is each name in the root of [analysis] that
    stands for what the name at [offset] stands for, that one too, in the order
    of the text. In the file above, from `copy` on either line, these are both
    `copy`, and from `shape` in `shape::sum` they are the `shape` of the
    declaration and those of both paths.

    Only names spelled as the one at [offset] are looked at. So `#include` in
    [module shape = #include "shape";] has none, though it stands for `shape`,
    and from `shape` the `again` of [module again = shape;] is not found.

    It is empty where {!at} is [None]. *)
