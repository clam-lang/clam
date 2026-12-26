include module type of Stdlib.List

(** {1 Not to be used}

    These search with OCaml's generic equality, and are slow on a long list. *)

val mem : 'a -> 'a list -> bool
[@@alert slow_search "match on the value, or use a Set or List.exists"]

val assoc : 'a -> ('a * 'b) list -> 'b
[@@alert slow_search "match on the value, or use a Map"]

val assoc_opt : 'a -> ('a * 'b) list -> 'b option
[@@alert slow_search "match on the value, or use a Map"]

val mem_assoc : 'a -> ('a * 'b) list -> bool
[@@alert slow_search "match on the value, or use a Map"]

val remove_assoc : 'a -> ('a * 'b) list -> ('a * 'b) list
[@@alert slow_search "use a Map"]

(** {1 Added} *)

val fold : init:'acc -> ('acc -> 'a -> 'acc) -> 'a list -> 'acc
(** [fold_left] with the starting value first and the list last. *)
