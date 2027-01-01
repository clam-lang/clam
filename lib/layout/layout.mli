(** How much room C gives a value of a type. The compiler needs it to report a
    type that is too large. The generated C has a struct for each struct, so it
    is the C compiler that lays them out in the program.

    {1 A struct and its padding}

    {v
    type Reading = struct {
        char kind;
        int count;
        short flags;
    };
    v}

    Each member starts at a multiple of its alignment, which for a number is its
    size. The bytes that are skipped for that are padding:

    {v
    byte    0      1   2   3   4   5   6   7   8   9   10  11
            +------+-----------+---------------+-------+-------+
            | kind |  padding  |     count     | flags |padding|
            +------+-----------+---------------+-------+-------+
    v}

    The size is 12 and the alignment is 4, that of `count`. The padding at the
    end makes the size a multiple of the alignment, so that in an array the next
    `count` is at a multiple of 4 too.

    With the members in the order `count`, `flags`, `kind` the size is 8:

    {v
    byte    0   1   2   3   4   5   6      7
            +---------------+-------+------+---+
            |     count     | flags | kind |pad|
            +---------------+-------+------+---+
    v}

    {1 The other types}

    {v
    type                                      size    alignment
    a number                                  its own its size
    a pointer, also an optional one           8       8
    int[] items            ptr, then len      16      8
    int[3] items           three in a row     12      4
    union { int a; double b; }                8       8
    v}

    A union has its members in one place, so it is as large as the largest. An
    enum union is a tag and then a union of its cases:

    {v
    type Shape = enum union { int side; double radius; void empty; };

    byte    0       4       8              16
            +-------+-------+---------------+
            |  tag  |padding| side / radius |
            +-------+-------+---------------+
    v} *)

type t = {
  size : Z.t;
      (** in bytes. A bit-field is counted as a whole one of its type, so that a
          struct with some can be smaller: one with two bit-fields of an
          `unsigned int`, of 3 and 5 bits, is 8 here, and 4 in C. *)
  alignment : int;  (** in bytes *)
}

val limit : Z.t
(** The size from which a type is reported as too large, 2 to the power 60. Not
    every C compiler accepts one of this size or more. *)

val is_too_large : t -> bool
(** [is_too_large layout] is whether the size is {!limit} or more. *)

val of_type : (Ty.Body_id.t -> Ty.body) -> Ty.t -> t
(** [of_type body_of t] is the layout of [t], where [body_of id] is the body of
    a struct, a union or an enum union that is in it. A [Ty.Void] takes no room,
    as in a case of an enum union with no payload.

    Apply it to [body_of] once and use the result for many types: each struct is
    then laid out once for all of them, and [body_of] is called once for it. So
    what it gives has to be final.

    An abstract type takes no room either. It can be a member only in the body
    of a functor, as `elem::Key`, and its size is not known there. The layout is
    then the least that it can be.

    It raises [Invalid_argument] for a function, which has no size and cannot be
    the type of a member or an element. *)

(** {1 The layout of a type from those of its parts}

    {!of_type} is made of these, and so is [Core_layout], for the types of Core.
*)

val nothing : t
(** [nothing] is what takes no room, as a value of `void`. *)

val pointer : t
(** [pointer] is any pointer, and [nullptr] too. *)

val slice : t
(** [slice] is `T[]` for any `T`. *)

val of_integer : Integer.t -> t
val of_floating : Floating.t -> t

val bool : t
(** [bool] is one byte. *)

val array : length:int -> t -> t
(** [array ~length element] is [length] of [element] in a row. *)

val in_order : t list -> t
(** [in_order members] is a struct of [members], with the padding between them
    and at the end. *)

val in_one_place : t list -> t
(** [in_one_place members] is a union of [members]. *)

val enum_union : tag:Integer.t -> t list -> t
(** [enum_union ~tag payloads] is an enum union whose cases have [payloads], and
    whose tag has the type [tag]. *)

val of_header : C_include.layout -> t
(** [of_header layout] is the size and the alignment of a struct of a C header,
    as the C compiler has them. *)

(** {1 The alignment of a part of a place} *)

val with_alignment : Qualifier.alignment -> t -> t
(** [with_alignment alignment layout] is that of a member which is declared with
    [alignment], and whose type has [layout]. *)

val can_be_in_array : t -> bool
(** [can_be_in_array layout] is whether the size is a multiple of the alignment.
    It is so for every type, but not for every place: after
    [typedef int wide __attribute__((aligned(16)));] the second `wide` of an
    array would be at 4. *)

val alignment_of_element : array:Qualifier.alignment -> t -> Qualifier.alignment
(** [alignment_of_element ~array element] is the alignment that every element of
    an array has, where the array is at a place with the alignment [array] and
    [element] is the layout of one. It is that of the array if the size of an
    element is a multiple of it:

    {v
    array      element                   each element
    More 16    size 16, alignment 8      More 16
    More 16    size 4, alignment 4       Own: the second is at 4
    Less 1     size 4, alignment 4       Less 1
    v}

    So it is for the elements of a slice and what is behind [p] in `p[i]`, with
    the alignment of what the pointer points to as [array]. *)

val alignment_of_member :
  outer:Qualifier.alignment ->
  declared:Qualifier.alignment ->
  t ->
  Qualifier.alignment
(** [alignment_of_member ~outer ~declared member] is the alignment of a member
    that is declared with [declared], and whose type has the layout [member], in
    a struct at a place with the alignment [outer]. It is less than [declared]
    if the struct is less aligned, and never more, also for the first member:

    {v
    outer      declared    member           the member
    More 16    Own         alignment 8      Own
    Less 2     Own         alignment 8      Less 2
    Less 2     Own         alignment 1      Own
    Less 2     More 16     alignment 8      Less 2
    v} *)
