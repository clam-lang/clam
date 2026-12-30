(** The types that C needs a declaration of before a module's code, in the order
    that C needs.

    Clam has array types and slice types, and C needs a struct for each of them.
    Those are found here along with the program's own structs:

    {v
    type Point = struct { int x; int y; };
    type Line = struct { Point from; Point to; };
    type Path = struct { Line[2] lines; Path*? next; Point[] marks; };
    v}

    An arrow is from a type to one that it has in it by value, which C must know
    first, as it is a part of the size. A pointer needs only a name, and so do
    the elements of a slice, which are behind a pointer:

    {v
              lines             element         from, to
        Path -------> Line[2] ---------> Line -----------> Point
         | |                                                 .
         | |   marks                                         .
         | +---------> Point[] . . . . . . . . . . . . . . . .   only a name
         |
         + . . next, a pointer to a Path . . . . . . . . . . .   only a name
    v}

    So {!in_definition_order} gives `Point`, `Line`, `Line[2]`, `Point[]` and
    then `Path`. There is always such an order, as no type can be inside itself
    by value. *)

(** One struct or union of the C. *)
type t =
  | Adt of Core.adt  (** a struct, a union or an enum union of a module *)
  | Incomplete of Core.ty
      (** a struct of C's whose members are not known, or an abstract type of
          another module, which is a struct in C whatever it is there. It is
          only declared. *)
  | Array of { element : Core.ty; length : int }
      (** a struct with a C array as its one member, as C cannot assign, pass or
          return an array *)
  | Slice of Core.slot
      (** a struct of a pointer to such a place and a length *)

val in_definition_order : ?also:Core.ty list -> Core.t -> t list
(** [in_definition_order core] is every such type in the module [core], once,
    each after the ones it has in it by value. The types in [also] are added to
    those that [core] names. *)

val having_member : Core.ty -> Core.t -> Symbol.Body_id.t list
(** [having_member ty core] is each struct, union and enum union in [core] with
    a member that has the type [ty], as {!in_definition_order} gives it. For
    `Line[2]` above it is `Path`. *)
