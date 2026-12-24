type t = { start : int; stop : int }

val make : int -> int -> t
val equal : t -> t -> bool

val text : string -> t -> string
(** The part of a source text that a span covers. *)

val pp : Format.formatter -> t -> unit
(** [start..stop]. *)

val to_string : t -> string
