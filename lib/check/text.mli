(** What is between the quotes of a string literal or a character constant. *)

(** The width of a unit in bits. *)
type width = Bits8 | Bits16 | Bits32

val width_of : Integer.t -> width
(** That of a unit of the type, which is one of C's character types. *)

type error =
  | Unknown_escape of string
  | Too_large of string  (** an escape whose value does not fit a unit *)
  | Not_a_character of string
      (** a universal character name of no Unicode character *)
  | Not_utf8
  | Several_characters  (** in a character constant *)
  | Several_units of string
      (** a character that one unit is too small for, in a character constant *)

val units : width -> string -> (int list, error) result
(** The text as UTF-8, UTF-16 or UTF-32, with its escapes replaced. A numeric
    escape is a unit and not a character, as in C. *)

val single_unit : width -> string -> (int, error) result
(** The unit that the text of a character constant is. It must not be empty. *)
