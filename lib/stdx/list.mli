(** OCaml's [List], without the searches that are slow. It hides the standard
    one everywhere in the compiler. *)

include module type of Stdlib.List

(** {1 Not to be used}

    Each of these compares the elements one by one, so that searching for every
    item of a list takes a time that grows with its square. They also compare
    with OCaml's generic equality, whatever the type has as its own.

    Using one is a compile error, whose message is the text here. *)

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
(** [fold ~init f xs] is [fold_left f init xs]: [f (f init x0) x1] for the list
    [[ x0; x1 ]]. The list is last, so that it can come from a [|>]. *)
