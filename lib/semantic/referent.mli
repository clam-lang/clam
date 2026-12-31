(** What a name in a checked file stands for: a symbol, a module, a functor, a
    module type or a member. {!Name.at} gives the referent of the name at an
    offset, and {!Name.spelled} those of every name spelled one way.

    {v
    the name                         its referent
    -------------------------------  ---------------------------------------
    copy, in auto copy = *p;         Symbol of the variable
    shape, in shape::sum             Module shape
    cell, in a = coll::cell(int_ord) Functor cell
    Ord, in module s : Ord = a;      Module_type Ord
    x, in copy.x                     Member x of the struct of copy's type
    v} *)

(** What a name stands for. *)
type t =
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

val same : t -> t -> bool
(** [same a b] is whether [a] and [b] are one symbol, module, functor, module
    type or member. Two symbols are compared by their ids, two modules as
    {!Modules.same_module} does, and two members by their body and index.

    It is no equality across checks: [a] and [b] must come from one check.
    {!Modules.same_module} compares some modules by the value itself, and two
    checks of one file make two such values, which are then not the same. *)
