(** OCaml's [String], with a few functions that cut one, and with maps and sets
    of strings. The functions raise [Invalid_argument] for a part that the
    string does not have. *)

include module type of Stdlib.String

val take : int -> string -> string
(** [take n s] is the first [n] characters of [s]: [take 2 "0x1F"] is ["0x"]. *)

val drop : int -> string -> string
(** [drop n s] is [s] without its first [n] characters: [drop 2 "0x1F"] is
    ["1F"]. *)

val slice : start:int -> stop:int -> string -> string
(** [slice ~start ~stop s] is the characters of [s] from [start] up to [stop],
    which is not included: [slice ~start:1 ~stop:3 "total"] is ["ot"]. *)

val find : from:int -> string -> string -> int option
(** [find ~from part s] is where the first [part] in [s] starts that is not
    before [from]: [find ~from:1 "a" "banana"] is [Some 1], and with [~from:2]
    it is [Some 3]. It is for a short [part]. *)

module Map : Stdlib.Map.S with type key = string
module Set : Stdlib.Set.S with type elt = string
