type t = { start : int; stop : int }

val make : int -> int -> t

val text : string -> t -> string
(** The part of a source text that a span covers. *)

val to_string : t -> string
