(** A tree as indented text, for tests: a node's kind on a line, then its
    children two columns further in. A node that holds only tokens is one line.
*)

val kind_name : Green.kind -> string
val pp_kind : Format.formatter -> Green.kind -> unit

val pp : Format.formatter -> Green.t -> unit
(** Prints the lines of a tree, each ended by a newline. *)

val to_string : Green.t -> string
