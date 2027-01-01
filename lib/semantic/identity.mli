(** What a name stands for, in a form that two names can be compared by, also
    when they are in two checks: two names are the same where their definitions
    are.

    {v
    module type Ord {
        type Key;
        int compare(Key a, Key b);     elem::compare and item::compare
    }                                  are defined here, but are not one
    module cell(elem : Ord) {
        int checks = 0;                a::checks and b::checks are defined
    }                                  here, and are one
    module a = cell(int_ord);
    module b = cell(int_ord);
    module tree(item : Ord) { ... }
    v}

    Two instances of a functor have one definition: what is written once in its
    body. But what is defined only in a module type has no code. Each module
    with the module type gives its own, so two such names are compared by what
    they are, as {!Named.same} does. *)

type place = { path : Path.t; start : Source.Offset.t }
(** Where a name is defined: the canonical path of its file
    ({!Workspace.canonical}), and the offset where the name starts there. *)

(** The identity of what a name stands for. Two are compared with {!same}. *)
type t =
  | Defined_at of place list
      (** the places that {!Definition.of_referent} finds: one, or a header for
          each that a module of C headers names *)
  | Declared_only of { referent : Named.referent; in_module_type : place list }
      (** what is defined in the braces of a module type, as `elem::compare`
          above, with the places there that {!Definition.of_referent} finds, or
          what is defined nowhere that a search found, with none *)

val of_referent : Workspace.t -> Driver.analysis -> Named.referent -> t
(** [of_referent workspace analysis referent] is the places where [referent],
    which a name in the root of [analysis] stands for, is defined, as
    {!Definition.of_referent} finds them. It is [Declared_only] if it is defined
    only in a module type, or has no place. *)

val same : t -> t -> bool
(** [same a b] is whether [a] and [b] are one thing: two that are defined in the
    same places, or two that are defined only in a module type and are one
    referent. Something that has no place is the same only as its own referent.
*)

(** What a name does with what it stands for. It is decided only by where the
    searches of {!Definition.of_referent} end. So the name in a declaration of a
    module defines or declares that module only where the module is its own, and
    uses it where it is another name for a module:

    {v
    module same = ints;                       same    Uses: ints is defined
    module shape = #include "shape";          shape   Uses: the file defines it
    module pair(m : Has) {
        module alias = m::inner;              alias   Declares: a module of
    }                                                 its own, whose definition
                                                      is that of m::inner
    v} *)
type role =
  | Defines
      (** the name is where {!Definition.of_referent} finds the definition: the
          `sum` of [int sum(Point* p) { return p.x + p.y; }] in `shape.clm`, a
          local where it is declared, and the `compare` of
          [module type Ord { int compare(Key a, Key b); }] *)
  | Declares
      (** the name is where the declaration is, and the definition is elsewhere:
          the `sum` of `int sum(Point* p);` in `shape.clmi` *)
  | Uses  (** any other name, as `sum` in `shape::sum(p)` *)

val role : Workspace.t -> Driver.analysis -> Name.t -> role
(** [role workspace analysis name] is what [name], in the root of [analysis],
    does with what it stands for. It searches for the definition, and then for
    the declaration, as {!Definition.of_referent} does. *)
