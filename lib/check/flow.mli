(** What is known at the point that control has reached, as a function is
    checked from its start to its end: whether control can get there, which
    variables may have no value yet, and which optionals are not null.

    {1 A variable that may have no value}

    {v
    int pick(bool b) {
        int x;
        if (b) {
            x = 1;
        }
        return x;
    }
    v}

    The check goes through this from top to bottom. At the `if` the path splits,
    and each side starts from what was known before it. After the `if` the sides
    join, and only what is true on both is still known:

    {v
                  int x;               declare: x may have no value
                    |
                  if (b)               branch
                 /      \
            holds        fails
              |            |
            x = 1;         |           assign: x has a value, on the left only
              |            |
               \          /
                return x;              is_unset: x may have no value
    v}

    So the `return` is an error:

    {v error: used variable `x` is possibly uninitialized v}

    {1 An optional that is not null}

    {v
    int read(int*? p) {
        if (p == nullptr) {
            return 0;
        }
        return *p;
    }
    v}

    {v
             if (p == nullptr)         branch
               /          \
           holds          fails        with_present: p is not null, on the right
             |              |
         return 0;          |          stop: control does not go on
                            |
                       return *p;      is_present: p is not null, so *p is allowed
    v}

    The left side never gets to the end of the `if`, so it has no say in what is
    known there.

    {1 How it is used}

    A [t] is at one point of the function at a time, which is called "here"
    below. Checking a statement moves it to the end of that statement. *)

type t

type facts
(** What is known at one point. It does not change when the [t] moves on. *)

type point
(** A place that control jumps to, such as the end of a loop, which each `break`
    in it jumps to. See {!section-jumps}. *)

val create : unit -> t
(** [create ()] is at a point that control can reach, where nothing is known. *)

val aside : t -> (unit -> 'a) -> 'a
(** [aside t f] is [f ()], which can check another function with [t] from its
    start. [t] is then back where it was. It is for a `constexpr` function that
    is checked where a `case` label calls it, in the middle of another one. *)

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

(** {1:jumps Jumps}

    A path that jumps is put aside with [goto], and joins the others when the
    check gets to where it leads, with [arrive]. This is a `while`, where
    [leave] is the point after it:

    {v
        forget what the loop assigns to
                 |
        +--> condition --- fails ---> goto leave ---+
        |        |                                  |
        |      holds                                |
        |        |                                  |
        |      body ------ break ---> goto leave ---+
        |        |                                  |
        +------ stop                          arrive leave
                                                    |
                                          what is after the loop
    v}

    The body is checked once, and nothing is carried back to the condition along
    the arrow on the left. That is what the [forget] at the top is for: what an
    earlier iteration may have changed is not known from the start. *)

val point : t -> point
(** [point t] is a new point, which nothing jumps to yet. *)

val goto : t -> point -> unit
(** [goto t point] says that control jumps from here to [point], as at a
    `break`, and does not go on, as after [stop]. *)

val arrive : t -> point -> unit
(** [arrive t point] moves to [point]. What is known there is what holds on
    every path to it: from each [goto t point] so far, and from here. *)

(** {1 Paths that split and join} *)

val either : facts -> facts -> facts
(** [either a b] is what is known where a path with [a] and a path with [b]
    join:

    {v
    in a                    in b                    in either a b
    ----------------------  ----------------------  ----------------------
    x has a value           x may have no value     x may have no value
    p is not null           p may be null           p may be null
    p is not null           p is not null           p is not null
    control cannot get here anything                what is in b
    v} *)

val branch : t -> facts * (unit -> 'a) -> facts * (unit -> 'b) -> 'a * 'b
(** [branch t (first_facts, check_first) (second_facts, check_second)] runs
    [check_first] from where [first_facts] hold, then [check_second] from where
    [second_facts] hold, and moves to where the ends of the two join. The result
    is what each gave. For an `if`, the facts are what is known where its
    condition holds and where it fails. *)

val is_reachable : t -> bool
(** [is_reachable t] is whether control can get here. *)

(** {1 Falling through}

    Going on from one case of a `switch` to the next is a warning, unless
    `[[fallthrough]];` says that it is meant:

    {v
    int weight(int n) {
        int total = 0;
        switch (n) {
            case 0:
                total = 1;
                [[fallthrough]];   // mark_fallthrough
                                   // falls_through: Some Marked
            case 1:                // enter_case
                total += 2;
                break;
                                   // falls_through: None
            default:               // enter_case
                break;
        }
        return total;
    }
    v}

    Without the `[[fallthrough]];` it would be [Some Unmarked] at the end of
    `case 0`, which is reported. *)

(** Whether every path to a point has met a `[[fallthrough]];` in this case. *)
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
