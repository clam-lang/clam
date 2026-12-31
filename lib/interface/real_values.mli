(** What the functions and variables of a module that has a module type stand
    for, as far as the files show that this one was read with.

    {v
    // main.clm
    module h = #include "counter.h";
    module own : Counts = h;
    module holding(elem : Any) {
        module inner : Counts = h;
    }
    module a = holding(ints);

    own::counter         ---->   h::counter
    a::inner::counter    ---->   the inner::counter of `holding`   ---->   h::counter
    v}

    `Mono` finds the same for the whole program, with what the `.clm` of each
    module says. This stops where that is needed: at a module that another
    `.clmi` only declares. It also stops at a name of a parameter, whose
    arguments {!Interface} looks at one by one. *)

type t

val create : Interface_intf.Types.realized -> t
(** [create realized] knows what [realized] says. What it needs for the modules
    that functors make is found when the first of them is asked for, and that
    looks at each application in [realized]. *)

val real : t -> Symbol.t -> Symbol.t
(** [real t symbol] is what [symbol] stands for, after as many steps as there
    are, or [symbol] itself. A module that is defined as itself was reported,
    and then it is one of those on the circle. *)
