(** What the names of a file stand for, as the phases found it when they
    resolved each name. An editor asks it what the name at an offset is, and
    where a thing is declared, without looking at the syntax again.

    {v
    // shape.clmi
    type Point = struct { int x; int y; };   x: Member 0 of the body at 13,
                                                declared here
    // main.clm
    module shape = #include "shape";
    int first(shape::Point p) {              p: Symbol of the parameter,
                                                declared here
        auto copy = p;                       copy: Symbol of the variable,
                                                declared here
                                             p: the parameter, used here
        return copy.x;                       copy: the variable, used here
    }                                        x: Member 0 of the body at 13
                                                of shape.clmi, used here
    v}

    `Interface` notes where each member of a body that it reads is declared.
    `Resolve` notes where each parameter, variable, type and enumerator in a
    function is declared, and the names of one word that use them. `Check` notes
    which member each name in a function stands for, as only it knows the type
    of `copy`. Each conses a {!name} onto a list as it meets it. The driver
    keeps the list of each file, and makes a {!t} of it only when an editor asks
    for it ({!of_names}). So far only these are noted: what is declared at the
    top level, and the paths to it, are not.

    {1 Why a sorted array}

    The list costs a cons and a {!name} for each name, in every compile. Nothing
    else is done unless an editor asks. Then {!of_names} copies the list into an
    array, sorts it by where each name starts, and {!at} is a binary search: O(n
    log n) once, and O(log n) for each question. The list is not in the order of
    the text: each phase conses the names in the order in which it meets them,
    so the last one first, the lists of the phases are joined, and the members
    are declared as each body is finished. So it is sorted once, and not checked
    first.

    A map by offset would do the same, with a node for each name, also where
    nobody asks. Only the declarations are in maps too, by what they declare, as
    {!declaration} asks by that. *)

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

type t
(** The names of one file that the phases noted. *)

val of_names : name list -> t
(** [of_names names] is the names [names] of one file, in any order. It costs
    O(n log n) for n names. A name that is noted twice, as where the check looks
    at an expression twice, is kept once.

    It raises [Invalid_argument] if two names start at one offset and stand for
    different things, or if a name declares something that is not a symbol or a
    member: the phases note only those so far. *)

val at : t -> Source.Offset.t -> name option
(** [at t offset] is the name whose span has the byte at [offset] in it. It is
    [None] where no name was noted: on a space, on a keyword, and on a name that
    the phases do not note yet. *)

val declaration : t -> referent -> Source.Span.t option
(** [declaration t referent] is the name that declares [referent] in the file:
    the `x` of [struct { int x; }] for a member, and the `copy` of `auto copy =
    p;` for a variable.

    It is [None] if [referent] is declared in another file, and for what the
    phases do not note yet: a symbol, a module, a functor or a module type that
    is declared outside of functions. It is [None] too for a member of a body
    that an instance of a module type makes, or that is read from a C header,
    which no name declares. *)
