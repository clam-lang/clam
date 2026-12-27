(** Which part of a module each line of its C was made from. *)

type t

val empty : t
val add : line:int -> Source.Span.t -> t -> t

val find : line:int -> t -> Source.Span.t option
(** By the number of the line, from 1. [None] for what no part of the module
    asks for, as the types and what is included. *)
