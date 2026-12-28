val of_tree : Green.t -> Token.t list
(** [of_tree tree] is the tokens of [tree], in the order of the source. *)

val lossless : Token.t list -> Green.t -> bool
(** [lossless tokens tree] is whether [tree] holds every one of [tokens], which
    it was parsed from, in order and nothing more. The end-of-file token is left
    out of the comparison, as it is in no tree. The tests of the parser check
    this for every program, correct or not. *)
