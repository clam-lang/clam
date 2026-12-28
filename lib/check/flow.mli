(** What is known at the point that control has reached, as a function is
    checked from its start to its end: whether control can get there, which
    variables may have no value yet, and which optionals are not null.

    {v
    int pick(bool b) {
        int x;         // declare: x may have no value
        if (b) {       // branch: each side starts from what is known here
            x = 1;     // assign: x has a value, on this side only
        }              // the sides join: x may have no value
        return x;      // is_unset: an error is reported
    }
    v}

    A [t] is at one point at a time, which is "here" below. Checking a statement
    moves it to the end of that statement. *)

type t

type facts
(** What is known at one point. It does not change when the [t] moves on. *)

type point
(** A place that control jumps to, as the end of a loop is for each `break` in
    it. *)

val create : unit -> t
(** [create ()] is at a point that control can reach, where nothing is known. *)

val start : t -> unit
(** [start t] moves to the start of another function: control can get there, and
    nothing is known. *)

val here : t -> facts
(** [here t] is what is known here, to come back to with [go_on]. *)

val go_on : t -> facts -> unit
(** [go_on t facts] moves to where [facts] hold, and forgets what was known
    here. *)

val stop : t -> unit
(** [stop t] says that control does not go on from here, as after `return`. The
    code that follows is still checked, with what was known, but it adds nothing
    to what is known where paths join. *)

val point : t -> point
(** [point t] is a new point, which nothing jumps to yet. *)

val goto : t -> point -> unit
(** [goto t point] says that control jumps from here to [point], as at a
    `break`, and does not go on, as after [stop]. *)

val arrive : t -> point -> unit
(** [arrive t point] moves to [point]. What is known there is what holds on
    every path to it: from each [goto t point] so far, and from here. *)

val either : facts -> facts -> facts
(** [either a b] is what is known where a path with [a] and a path with [b]
    join. A variable may have no value if it may have none in one of them, and
    is not null only if it is not in both. If control cannot get to one of them,
    it is the other. *)

val branch : t -> facts * (unit -> 'a) -> facts * (unit -> 'b) -> 'a * 'b
(** [branch t (first_facts, check_first) (second_facts, check_second)] runs
    [check_first] from where [first_facts] hold, then [check_second] from where
    [second_facts] hold, and moves to where the ends of the two join. The result
    is what each gave. For an `if`, the facts are what is known where its
    condition holds and where it fails. *)

val is_reachable : t -> bool
(** [is_reachable t] is whether control can get here. *)

(** {1 Falling through}

    Whether each path to here has said, with `[[fallthrough]];`, that it goes on
    to the next case of a `switch`. *)

type fallthrough = Unmarked | Marked

val mark_fallthrough : t -> unit
(** [mark_fallthrough t] is for a `[[fallthrough]];` here. *)

val falls_through : t -> fallthrough option
(** [falls_through t], at the end of a case, is whether every path that goes on
    to the next one is [Marked]. It is [None] if control does not go on, as
    after a `break`. *)

val enter_case : t -> unit
(** [enter_case t] is for the start of a case: a `[[fallthrough]];` in the one
    before it does not count for this one. *)

(** {1 Variables} *)

val declare : t -> Symbol.t -> unit
(** [declare t symbol] is for a declaration of [symbol] without an initializer:
    it has no value yet. *)

val assign : t -> Symbol.t -> unit
(** [assign t symbol] is for an assignment to [symbol]: it has a value from here
    on. If it was known not to be null, that is forgotten. *)

val is_unset : t -> Symbol.t -> bool
(** [is_unset t symbol] is whether [symbol] has no value on some path to here.
    It is false where control cannot get. *)

val with_present : Symbol.t -> facts -> facts
(** [with_present symbol facts] is [facts], and that [symbol] is not null. It is
    for the side of a condition such as `p != nullptr` where [symbol] was found
    not to be. *)

val is_present : t -> Symbol.t -> bool
(** [is_present t symbol] is whether [symbol] is known not to be null here, so
    that it can be read as a `T*` and not a `T*?`. *)

val forget : t -> Symbol.Set.t -> unit
(** [forget t symbols] forgets that any of [symbols] is not null. It is for the
    start of a loop that assigns to them, as an iteration before this one may
    have made them null. *)
