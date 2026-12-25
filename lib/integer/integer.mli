(** C's integer types. Two are the same type only if C says so: `long` and `long
    long` are different, though both have 64 bits. *)

type sign = Signed | Unsigned
type rank = Char | Short | Int | Long | Long_long

type t =
  | Plain_char of sign
      (** `char`, with the sign it has on the target. It is neither `signed
          char` nor `unsigned char`. *)
  | Ranked of rank * sign

val int : t
val equal : t -> t -> bool

val all : sign -> t list
(** Every type, with the sign of `char`. *)

val sign : t -> sign
val width : t -> int
val min : t -> Z.t
val max : t -> Z.t

val fits : t -> Z.t -> bool
(** Whether the type has the value. *)

type range = { from : Z.t; to_ : Z.t }
(** with both ends *)

val range : t -> bits:int -> range
(** The values of a bit-field of the type, with so many bits. *)

val is_in : range -> Z.t -> bool
val pp_range : Format.formatter -> range -> unit

val unsigned : t -> t
(** The unsigned type of the same rank. *)

val wrap : t -> Z.t -> Z.t
(** The value of the type with the same low bits. *)

val contains : t -> t -> bool
(** Whether the first type has every value of the second. *)

val promoted : t -> t
(** By C's integer promotions: `int` for a type narrower than that. *)

val wider : t -> t -> t
(** The type that C converts both to for arithmetic, once they are promoted. *)

val for_values : Z.t list -> t option
(** The type of an enum with these values and no fixed type: `int` if it has
    them all, or else the first of the larger types that does. *)

val for_next : t -> Z.t -> t
(** The type of an enumerator with this value that is one more than one of the
    given type, by C23: the same type if it has the value, or else a larger one
    of the same sign. If there is none, that of [for_values], as in Clang. *)

val pp : Format.formatter -> t -> unit
(** As C writes it: [unsigned long]. *)
