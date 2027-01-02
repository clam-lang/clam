(** Decodes what is between the quotes of a string literal or a character
    constant.

    A string is a list of units: numbers of 8, 16 or 32 bits, by its prefix. A
    character is encoded in as many as it needs, and a numeric escape is one
    unit as it stands:

    {v
    source          width     units
    "h\n"           Bits8     104 10
    "\xe9"          Bits8     233         one unit, not a character
    u8"\u00e9"      Bits8     195 169     the character U+00E9 as UTF-8
    u"\u00e9"       Bits16    233         the same character as UTF-16
    v} *)

(** The width of a unit in bits. *)
type width = Bits8 | Bits16 | Bits32

val width_of : Integer.t -> width
(** [width_of ty] is the width of a unit of the type [ty]. It raises if [ty] is
    not as wide as one of C's character types. *)

(** What is wrong. The string is the escape or the character as it is written.
*)
type error =
  | Unknown_escape of string  (** `'\q'`, or a `\u` with too few digits *)
  | Too_large of string
      (** `'\xfff'`: an escape whose value does not fit a unit *)
  | Not_a_character of string
      (** a `\U` with the number of no Unicode character *)
  | Not_utf8  (** The source has bytes that are no character. *)
  | Several_characters  (** `'ab'`, a character constant with two *)
  | Several_units of string
      (** `'\u00e9'`: a character constant whose character needs more units *)

val units : width -> string -> (int list, error) result
(** [units width text] is [text] as UTF-8, UTF-16 or UTF-32, with its escapes
    replaced. [text] is what is between the quotes. A numeric escape is a unit
    and not a character, as in C. *)

val single_unit : width -> string -> (int, error) result
(** [single_unit width text] is the one unit that [text], of a character
    constant, stands for. [text] must not be empty. *)

val malformed : Source.Span.t -> error -> Source.Diagnostic.t
(** [malformed span error] is for what is wrong between the quotes of a string
    or a character. [error] says what, and {!type-error} has an example of each:

    {v
    '\q';

    error: unknown escape sequence `\q`
    v} *)
