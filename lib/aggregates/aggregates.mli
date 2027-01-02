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
    name and not its members, and a module is not compiled by `clang` again when
    a struct changes that it only passes on:

    {v
    // lib.clmi                   // main.clm
    type Total;                   int main() {
    Total* total();                   return lib::read(lib::total());
    int read(Total* t);           }
    v}

    `Mono` finds that `Total` is a struct of `lib.clm`. The C of `main` has a
    `struct clam_lib_e8acc63b_Total;` and nothing about what is in it. *)

(** One struct, union or typedef of the C. *)
type t =
  | Adt of Core.adt  (** a struct, a union or an enum union of a module *)
  | Declared of Core.declaration
      (** one that C needs the name of, and not the size *)
  | Incomplete of Core.ty
      (** The same, for a struct of C's whose members are not known, and for an
          array or a slice that only a pointer leads to. *)
  | Array of { element : Core.ty; length : int }
      (** a struct with a C array as its one member, as C cannot assign, pass or
          return an array *)
  | Slice of Core.slot
      (** a struct of a pointer to such a place and a length *)
  | Aligned of Core.slot
      (** a place with another alignment than its type has by itself. C can only
          say that of a pointer's pointee with a typedef, which has to come
          after the whole type. *)

val in_definition_order : Core.t -> t list
(** [in_definition_order core] is every such type that the C of [core] needs,
    once: first those that are only declared, and then the others, each after
    the ones it has in it by value. *)

val with_what_is_behind_pointers : ?also:Core.ty list -> Core.t -> t list
(** [with_what_is_behind_pointers ~also core] is every such type that the code
    of [core] or a type in [also] leads to, in the same order. For `Path` it has
    the definition of `Point` too. {!Core_layout} looks at the size of each. *)

val used_in_core : Core.t -> Core.adt Symbol.Body_id.Map.t
(** [used_in_core core] is those of the [adts] of [core] that its imports,
    variables and functions lead to, also behind pointers.

    {v
    type Point = struct { int x; int y; };
    type Line = struct { Point from; Point to; };
    type Unused = struct { long z; };

    int length(Line* line) { return line.to.x - line.from.x; }
    v}

    `length` names `Line`, and `Line` has a `Point` in it. Nothing leads to
    `Unused`. If the C had it as well, the module would be compiled again when
    `Unused` changes. *)

(** {1 What a module needs}

    [Mono] asks this for a module whose Core has the real types in it, but not
    yet the structs. *)

type definitions = {
  find : Symbol.Body_id.t -> Core.adt option;
      (** the whole struct, which is asked for once, and only if it is needed.
          It is [None] for one that a C header only declares. *)
  declaration : Symbol.Body_id.t -> Core.declaration option;
      (** the same without the members *)
  is_whole_behind_pointers : Symbol.Body_id.t -> bool;
      (** whether to give the whole struct also if only a pointer leads to it *)
}
(** Where the structs are looked for, by their ids. *)

type needed = {
  adts : Core.adt Symbol.Body_id.Map.t;
  declared : Core.declaration Symbol.Body_id.Map.t;
}

val needed_in_core : definitions -> Core.t -> needed
(** [needed_in_core definitions core] is each struct, union and enum union that
    the imports, variables and functions of [core] lead to. The [adts] and
    [declared] of [core] itself are not looked at.

    One is whole if C needs its size, as that of a variable, or if
    [is_whole_behind_pointers] says so. Any other one is only declared, and
    nothing asks what is in it. After

    {v
    // f0.clm                                     // main.clm
    type T = struct { f1::T* next; int n; };      f0::T* t = f0::get();
    v}

    `main` needs the name of `f0::T`, so nobody has to find out there what the
    `f1::T` is that `f1.clmi` hides. *)

val needed_in_types : definitions -> Core.ty list -> needed
(** [needed_in_types definitions types] is as {!needed_in_core}, for values of
    [types]. *)

val used_of_headers : Core.t -> Core.import list
(** [used_of_headers core] is each variable and macro of a C header that [core]
    uses, and each function that it takes the address of, once, with the type
    that it was checked with. With

    {v
    module c = #include "<stdlib.h>";

    int magnitude(int n) {
        int(int)* f = c::abs;
        return n == 0 ? c::rand() : f(n);
    }
    v}

    it is `abs` as an `int(int)`. `rand` is only called, and C checks the types
    of a call itself. A constant is not among them, as there is only its value
    in Core. *)

(** Something that code uses, for {!first_use}. *)
type used =
  | Type of t
  | Global of Core.global  (** a variable, or a function as a value *)
  | Called of Core.global  (** a function that is called by its name *)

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
