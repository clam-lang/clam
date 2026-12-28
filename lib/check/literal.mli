(** The values and the types of number and character constants.

    The lexer only finds where a constant ends. This reads what is in it, and
    gives it the type that C does:

    {v
    1'000           1000         int
    2147483648      2147483648   long, as an int does not have it
    0x80000000      2147483648   unsigned int, as it is not decimal
    1u              1            unsigned int
    1.5f            1.5          float
    'a'             97           int
    u'a'            97           unsigned short
    v} *)

type whole = {
  value : Z.t;
  types : Integer.t list;
      (** the types that C lets it have (6.4.4), in order. Its type is the first
          one that has its value: see [integer_type]. *)
}
(** An integer constant, or a character. *)

type real = {
  digits : string;
      (** the number as it is written, without its suffix and separators, as
          [Floating.of_literal] takes it: ["1.5"] *)
  ty : Floating.t;  (** the type that its suffix gives it *)
}
(** A floating constant. *)

type number = Whole of whole | Real of real

type t =
  | Number of number
  | Not_implemented of string
      (** what is not, with its verb: "the suffix `wb` is" *)
  | Wrong of Text.error  (** what is wrong between the quotes of a character *)
  | Malformed  (** The lexer has reported it. *)

val integer : string -> t
(** [integer text] is the integer constant that is written as [text]: ["0x1F"],
    ["0b101"], ["017"], ["1'000"] or ["10ull"]. *)

val floating : string -> long_double:Floating.extended -> t
(** [floating text ~long_double] is the floating constant that is written as
    [text]: ["1.5e3f"] or ["0x1p-2"]. [long_double] is the format that the
    target has for a `long double`. *)

val character : string -> prefix:Token.string_prefix -> unit_type:Integer.t -> t
(** [character text ~prefix ~unit_type] is the character constant with [text]
    between its quotes. [unit_type] is the type of an element of a string with
    that [prefix], such as `char` for no prefix.

    With a prefix, the constant has the type [unit_type]. Without one it is an
    `int` with the value it has as a `char` (6.4.4.5): `'\xff'` is -1 where
    `char` is signed, and 255 where it is not. *)

val integer_type : whole -> Integer.t option
(** [integer_type whole] is the type that C gives [whole]. It is [None] if the
    value is too large for each of its types.

    {v
    2147483648       [ int; long; long long ]            long
    0x80000000       [ int; unsigned int; long; ... ]    unsigned int
    v} *)
