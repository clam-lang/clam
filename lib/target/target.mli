(** What the machine a program is compiled for decides about C's types. *)

type t = {
  char : Integer.sign;  (** of `char` *)
  int64 : Integer.rank;  (** of the type `int64_t` is *)
  wchar : Integer.t;  (** the type `wchar_t` is *)
  long_double : Floating.extended;
}

val host : t
(** The machine the compiler was built for, which is the only target so far. *)
