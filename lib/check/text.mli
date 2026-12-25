(** What is between the quotes of a string literal or a character constant. *)

(** The width of a unit in bits. *)
type width = Bits8 | Bits16 | Bits32

type error =
  | Unknown_escape of string
  | Too_large of string  (** an escape whose value does not fit a unit *)
  | Not_a_character of string
      (** a universal character name of no Unicode character *)
  | Not_utf8

val units : width -> string -> (int list, error) result
(** The text as UTF-8, UTF-16 or UTF-32, with its escapes replaced. A numeric
    escape is a unit and not a character, as in C. *)
