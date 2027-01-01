(** Compares what two checks found, for the tests of interface artifacts. *)

val equal : 'a -> 'a -> bool
(** [equal a b] is whether [a] and [b] are written to the same bytes, with each
    value written out wherever it is used. So it does not matter what is shared
    in them.

    OCaml's own comparison refuses the application of a functor, which a type
    can have in it ({!Symbol.Application.t}). Maps with the same bindings can
    differ here, if they were made in another order. *)
