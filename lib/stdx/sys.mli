(** OCaml's [Sys], with {!args}. *)

include module type of Stdlib.Sys

val args : string list
(** The arguments of the command line, without the program's name. *)
