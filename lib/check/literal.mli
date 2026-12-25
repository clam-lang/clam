(** The values of number and character constants. *)

type number = {
  value : Z.t;
  suffixed : bool;  (** so that it has a type of its own *)
  types : Integer.t list;
      (** those C lets it have (6.4.4), of which the first that has its value is
          its type *)
}

type t =
  | Number of number
  | Not_implemented of string  (** what is not, with its verb *)
  | Wrong of Text.error
  | Malformed  (** which the lexer has reported *)

val integer : string -> t
(** From the constant as it is written: ["0x1F"], ["1'000"]. *)

val character : string -> t
(** From the constant as it is written, with its quotes. *)

val ty : number -> Integer.t option
(** The type C gives it, which it has where its context requires none. [None] if
    it is too large for any. *)
