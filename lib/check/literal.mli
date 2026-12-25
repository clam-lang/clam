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

type value = Whole of whole | Real of real

type number = {
  value : value;
  suffixed : bool;  (** so that it has a type of its own *)
}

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

val character : string -> t
(** From the constant as it is written, with its quotes. *)

val integer_type : whole -> Integer.t option
(** The type C gives it, which it has where its context requires none. [None] if
    it is too large for any. *)
