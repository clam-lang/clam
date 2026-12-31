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

    So if a function has a variable of the type `Path`, {!in_definition_order}
    gives `Point`, which is only declared, and then `Line`, `Line[2]`, `Point[]`
    and `Path`. There is always such an order, as no type can be inside itself
    by value.

    {1 What is only declared}

    `Point` above is behind a pointer and no code looks into it. So C gets its
    name and not its members, and a module is not compiled by `cc` again when a
    struct changes that it only passes on:

    {v
    // lib.clmi                   // main.clm
    type Total;                   int main() {
    Total* total();                   return lib::read(lib::total());
    int read(Total* t);           }
    v}

    `Mono` finds that `Total` is a struct of `lib.clm`. The C of `main` has a
    `struct clam_lib_e8acc63b_Total;` and nothing about what is in it. *)

(** One struct or union of the C. *)
type t =
  | Adt of Core.adt  (** a struct, a union or an enum union of a module *)
  | Declared of Core.adt  (** one that C needs the name of, and not the size *)
  | Incomplete of Core.ty
      (** The same, for a struct of C's whose members are not known, and for an
          array or a slice that only a pointer leads to. *)
  | Array of { element : Core.ty; length : int }
      (** a struct with a C array as its one member, as C cannot assign, pass or
          return an array *)
  | Slice of Core.slot
      (** a struct of a pointer to such a place and a length *)

val in_definition_order : Core.t -> t list
(** [in_definition_order core] is every such type that the C of [core] needs,
    once: first those that are only declared, and then the others, each after
    the ones it has in it by value. *)

val with_what_is_behind_pointers : ?also:Core.ty list -> Core.t -> t list
(** [with_what_is_behind_pointers ~also core] is every such type that the code
    of [core] or a type in [also] leads to, in the same order. For `Path` it has
    the definition of `Point` too. {!Core_layout} looks at the size of each. *)

(** Something that code uses, for {!first_use}. *)
type used = Type of t | Global of Core.global

val first_use : (used -> bool) -> Core.t -> (Path.t * Source.Span.t) option
(** [first_use is_wanted core] is where [core] first uses something that
    [is_wanted], with the file that it is in. That is the innermost statement
    that does, the name of a function if its parameters or its result do, or a
    variable of the module. A type is used where C has to know it, so for a
    `Path` it is asked about each type that {!in_definition_order} has for it.

    It goes through [core] again for each statement, so it is for an error. *)

val having_member : Core.ty -> Core.t -> Symbol.Body_id.t list
(** [having_member ty core] is each struct, union and enum union in [core] with
    a member that has the type [ty], as {!with_what_is_behind_pointers} gives
    it. For `Line[2]` above it is `Path`. *)
