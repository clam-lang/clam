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
  sizes : int list;  (** the sizes to measure, each twice the one before *)
  program : int -> t;  (** [program n] has [n] of the construct in it *)
}

val constructs : construct list
(** The constructs whose cost is measured as their number grows. *)

val mixed : int -> t
(** [mixed n] has [n] functions, locals, enum values, modules that are written
    in the file and functor applications in one program, and ten modules
    whatever [n] is. *)
