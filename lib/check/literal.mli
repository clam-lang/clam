(** The values of number and character constants. *)

type t =
  | Value of int
  | Too_large  (** for any type *)
  | Suffixed of string
  | Not_implemented

val integer : string -> t
(** From the constant as it is written: ["0x1F"], ["1'000"]. *)

val character : string -> t
(** From the constant as it is written, with its quotes. *)
