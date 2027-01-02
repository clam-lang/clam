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

type edited = {
  name : string;
  sizes : int list;  (** the sizes to measure, each twice the one before *)
  program : int -> t;  (** [program n] has [n] of the construct in it *)
  edited_main : int -> string;
      (** [edited_main n] is the text of [main.clm] of [program n] after the
          edit, which changes one literal in a function *)
}
(** A program that is checked again after a small edit to [main.clm], as an
    editor does after each change. *)

val constructs : construct list
(** The constructs whose cost is measured as their number grows. *)

val edited : edited list
(** The programs whose check after an edit is measured: one that includes many
    interfaces, each of 100 declarations, one that includes many interfaces that
    each import [<stdio.h>], and one of many functions. *)

val mixed : int -> t
(** [mixed n] has [n] functions, locals, enum values, modules that are written
    in the file and functor applications in one program, and ten modules
    whatever [n] is. *)
