(** The programs of Clam that the benchmarks compile. They are generated, so
    that each can be had in any size. *)

(** What compiling a program has to give. *)
type expected = Compiles | Errors of int  (** so many errors, and no output *)

type t = {
  files : (string * string) list;
      (** the name and the text of each file. [main.clm] is compiled, and the
          others are what it includes. *)
  expected : expected;
}

type construct = {
  name : string;
  sizes : int list;
      (** the sizes to measure, each twice the one before: the time should
          double too *)
  program : int -> t;  (** [program n] has [n] of the construct in it *)
}

val constructs : construct list
(** One for each part of the language whose cost could grow faster than the
    program. *)

val mixed : int -> t
(** [mixed n] has [n] of each construct that compiles, in one program. *)
