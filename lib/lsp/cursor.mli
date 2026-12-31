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
    x, in copy.x            Member x of the struct `shape::Point`, which
                            the check found from the type of `copy`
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
  | Member of Members.declared
      (** the `x` of `copy.x`, of [{ .x = 1 }] and of [struct { int x; }] *)

type t = {
  span : Source.Span.t;  (** the word that the cursor is on *)
  subject : subject;
}

val at : Driver.analysis -> Source.Offset.t -> t option
(** [at analysis offset] is the name at [offset] in the root of [analysis], or
    the one that ends there, as an editor has the cursor behind a word that was
    just typed.

    It is [None] where there is no name, or one that could not be resolved. A
    member is found only where the check found it, so not in a function that has
    an error before it. *)

val same_subject : subject -> subject -> bool
(** [same_subject a b] is whether [a] and [b] are one symbol, module, functor,
    module type or member. Two symbols are compared by their ids, two modules as
    {!Modules.same_module} does, and two members by their body and index. Only
    subjects of one check can be compared. *)

val word_at : Driver.analysis -> Source.Offset.t -> string option
(** [word_at analysis offset] is the name that {!at} finds at [offset], as it is
    spelled: `sum` in `shape::sum`. It is [None] where {!at} is, and where the
    cursor is on a word that is no name, as `#include` in
    [module shape = #include "shape";], though that stands for `shape`. *)

val named : Driver.analysis -> string -> t list
(** [named analysis name] is each name in the root of [analysis] that is spelled
    [name], with what it stands for, in the order of the text. A name that
    stands for nothing, as `x` in `copy.x`, is left out. *)
