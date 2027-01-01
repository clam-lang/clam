(** Orders that are made of others. *)

val lexicographic : (unit -> int) list -> int
(** [lexicographic parts] is the first of the [parts] that is not 0, or 0. Those
    after it are not asked for. With [a] and [b] as two points:

    {[
    Order.lexicographic
      [ (fun () -> Int.compare a.x b.x); (fun () -> Int.compare a.y b.y) ]
    ]} *)
