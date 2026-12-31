(** What a {!Workspace} finds out once and asks for again, as the checks of the
    files that its queries go through. *)

val find_or_add : ('key, 'value) Hashtbl.t -> 'key -> (unit -> 'value) -> 'value
(** [find_or_add table key compute] is what [table] has for [key], or else the
    result of [compute], which [table] then keeps for [key]. *)
