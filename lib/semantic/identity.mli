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

val through_aliases :
  Workspace.t -> Driver.analysis -> Named.referent -> Named.referent
(** [through_aliases workspace analysis referent] is what [referent] stands for
    where an instance has two modules for one, as {!Instances} finds in the root
    of [analysis]:

    {v
    module type Holds {
        module order : Any;
        module again = order;
    }
    module cell(e : Holds) {
        int twice(e::order::Key key) { return e::again::rank(key); }
    }
    v}

    It is `e::order` for `e::again`, and the `rank` of `e::order` for
    `e::again::rank`. It is [referent] itself for anything else. *)

val of_referent : Workspace.t -> Driver.analysis -> Named.referent -> t
(** [of_referent workspace analysis referent] is the places where [referent],
    which a name in the root of [analysis] stands for, is defined, as
    {!Definition.of_referent} finds them. It is [Declared_only] if it is defined
    only in a module type, or has no place, with the referent that
    {!through_aliases} gives. *)

val same : t -> t -> bool
(** [same a b] is whether [a] and [b] are one thing: two that are defined in the
    same places, or two that are defined only in a module type and are one
    referent. Something that has no place is the same only as its own referent.
*)

val is_defined_at : t -> place -> bool
(** [is_defined_at identity place] is whether [place] is one of the places of
    [identity]: where {!Definition.of_referent} found the definition, or the
    place in the braces of a module type that declares it. *)

(** What a name does with what it stands for. A name that the phases noted as a
    declaration ({!Named.site}) defines it where {!is_defined_at} says, and
    declares it anywhere else. Any other name uses it. So the name in the
    declaration of a module defines or declares that module only where the
    module is its own, and uses it where it is another name for a module:

    {v
    module same = ints;                       same    Uses: an alias
    module shape = #include "shape";          shape   Uses: names the file
    module pair(m : Has) {
        module alias = m::inner;              alias   Declares: a module of
    }                                                 its own, whose definition
                                                      is that of m::inner
    v} *)
type role =
  | Defines
      (** the name declares what it stands for, at a place of its identity: the
          `sum` of [int sum(Point* p) { return p.x + p.y; }] in `shape.clm`, a
          local where it is declared, and the `compare` of
          [module type Ord { int compare(Key a, Key b); }] *)
  | Declares
      (** the name declares what it stands for, and the definition is elsewhere:
          the `sum` of `int sum(Point* p);` in `shape.clmi` *)
  | Uses  (** any other name, as `sum` in `shape::sum(p)` *)

val role : t -> Named.site -> at:place -> role
(** [role identity site ~at] is what a name at [at] does with what it stands
    for, whose identity is [identity], where the phases noted [site] for the
    name. It searches nothing, so a client that has the identity of each
    referent pays for the role of each name only a comparison of places. *)
