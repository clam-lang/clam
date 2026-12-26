(** The values of number and character constants. *)

type whole = {
  value : Z.t;
  types : Integer.t list;
      (** those C lets it have (6.4.4), of which the first that has its value is
          its type *)
}

type real = {
  digits : string;  (** as [Floating.of_literal] takes them *)
  ty : Floating.t;  (** that C gives it *)
}

type number = Whole of whole | Real of real

type t =
  | Number of number
  | Not_implemented of string  (** what is not, with its verb *)
  | Wrong of Text.error
  | Malformed  (** which the lexer has reported *)

val integer : string -> t
(** From the constant as it is written: ["0x1F"], ["1'000"]. *)

val floating : string -> long_double:Floating.extended -> t
(** From the constant as it is written: ["1.5e3f"], ["0x1p-2"]. [long_double] is
    what the target has that type be. *)

val character : string -> prefix:Token.string_prefix -> unit_type:Integer.t -> t
(** From the text between the quotes. [unit_type] is the type of an element of a
    string with that prefix. The constant has that type too, or without a prefix
    is an `int` with the value it has as a `char` (6.4.4.5). *)

val integer_type : whole -> Integer.t option
(** The type C gives it. [None] if it is too large for any. *)
