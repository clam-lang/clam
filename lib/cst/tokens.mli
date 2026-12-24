val of_tree : Green.t -> Token.t list
(** The tokens of a tree, in the order of the source. *)

val lossless : Token.t list -> Green.t -> bool
(** Whether a tree holds every one of the tokens it was parsed from, in order,
    the end-of-file token aside. *)
