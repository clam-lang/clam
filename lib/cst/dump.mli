(** A tree as indented text, for tests: a node's kind on a line, then its
    children two columns further in. A node that holds only tokens is one line.
*)

val to_string : Green.t -> string
