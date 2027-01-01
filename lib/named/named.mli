(** What the names of a file stand for, as the phases found it when they
    resolved each name. An editor asks it what the name at an offset is, and
    where a thing is declared, without looking at the syntax again.

    {v
    // shape.clmi
    type Point = struct { int x; int y; };   x: Member 0 of the body at 13,
                                                declared here
    // main.clm
    module shape = #include "shape";
    int first(shape::Point p) {
        return p.x;                           x: Member 0 of the body at 13
    }                                            of shape.clmi, used here
    v}

    `Interface` notes where each member of a body that it reads is declared, and
    `Check` which member each name in a function stands for, as only it knows
    the type of `p`. The driver makes one {!t} for each file from what the
    phases noted there ({!of_names}). So far only members and the cases of enum
    unions are noted.

    {1 Why an array}

    The phases note the names as they meet them, which is mostly in the order of
    the text, into a growable array. {!of_names} sorts them once, if they are
    not in order already, and {!at} is then a binary search. This costs less in
    every compile than a map by offset, which allocates a node for each name,
    and most compiles never ask {!at}. Only the declarations are in a map, by
    what they declare, as {!member_declaration} asks by that. *)

(** {1 Referents} *)

type member = {
  body_id : Symbol.Body_id.t;
      (** the struct, union or enum union that has it, which is the inner one
          for a member of an anonymous struct in another *)
  index : int;
      (** its place among the members of the body, as [Ty.all_members] lists
          them *)
}
(** A member or a case, as `x` of [type Point = struct { int x; int y; };] is
    the member 0 of the body of `Point`. *)

module Member_map : Map.S with type key = member

(** What a name stands for. *)
type referent =
  | Symbol of Symbol.t  (** `copy` in `auto copy = *p;`, or `sum` *)
  | Module of { name : string; module_ : Modules.t }
      (** the `inner` of `module inner : Any;`, by the [name] that the program
          has there: a module in a module type has no other *)
  | Functor of Symbol.Application.functor_
      (** where it is applied, or gets another name: the `cell` of `module b =
          coll::cell(int_ord);` *)
  | Module_type of { name : string; declares : Modules.t }
      (** the `Ord` of `module s : Ord = a;`, by the last [name] of its path *)
  | Member of member
      (** the `x` of `copy.x`, of [{ .x = 1 }], of `case .x(n):` and of
          [struct { int x; }] *)

val same : referent -> referent -> bool
(** [same a b] is whether [a] and [b] are one symbol, module, functor, module
    type or member. Two symbols are compared by their ids, two modules as
    {!Modules.same_module} does, and two members by their body and index.

    It is no equality across checks: [a] and [b] must come from one check.
    {!Modules.same_module} compares some modules by the value itself, and two
    checks of one file make two such values, which are then not the same. *)

(** {1 The names of a file} *)

(** What a name does with its referent. *)
type site =
  | Declares_here  (** the `x` of [struct { int x; }] *)
  | Uses_here  (** the `x` of `copy.x` *)

type name = { span : Source.Span.t; referent : referent; site : site }
(** A name in the text, what it stands for, and whether it declares that. *)

val declaring_members : Source.Span.t Member_map.t -> name list
(** [declaring_members member_names] is a name that declares each member of
    [member_names], at its span there: the `x` of [struct { int x; }]. *)

type t
(** The names of one file that the phases noted. *)

val of_names : name list -> t
(** [of_names names] is the names [names] of one file, in any order. A name that
    is noted twice, as where the check looks at an expression twice, is kept
    once.

    It raises [Invalid_argument] if two names start at one offset and stand for
    different things, or if a name declares something that is not a member: the
    phases note only those so far. *)

val at : t -> Source.Offset.t -> name option
(** [at t offset] is the name whose span has the byte at [offset] in it. It is
    [None] where no name was noted: on a space, on a keyword, and on a name that
    the phases do not note yet. *)

val member_declaration : t -> member -> Source.Span.t option
(** [member_declaration t member] is the name that declares [member] in the
    file, as the `x` of [struct { int x; }]. It is [None] if the body of
    [member] is written in another file, or is made by an instance of a module
    type or read from a C header, which no name declares. *)
