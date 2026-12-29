(** A functor application that has no name, where one is needed. [f] is a
    functor here, and [a] a module. Both of these need a name for `f(a)` first,
    as `module m = f(a);`:

    {v
    f(a)::T x;              a functor application cannot be used in a path
    module b = g(f(a));     a functor application cannot be used as an argument
    v} *)

val in_path : Machinery.state -> unit
(** [in_path st] is for a [::] that follows [f(a)]. It reports it, and skips it
    and the names after it in an error tree. *)

val as_argument : Machinery.state -> Machinery.mark -> first:int -> unit
(** [as_argument st start ~first] is for the [(] after a functor argument that
    starts at the mark [start], with the token at position [first]. It reports
    [f(a)] as a whole and wraps it in an error tree. *)
