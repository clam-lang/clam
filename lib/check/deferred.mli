(** A `defer` that control has reached, which waits for its block to be left.

    The rest of the compiler does not know `defer`. The checker puts the
    deferred statement at each exit from the block, as if it were written there.

    {1 A block with several exits}

    {v
    void close_it(int file) {}

    int work(int file, int n) {
        defer close_it(file);         // A
        while (n > 0) {
            defer n -= 1;             // B
            if (n == 3) {
                break;                // leaves the loop: B
            }
            if (n == 5) {
                return n;             // leaves both: B, then A
            }
        }                             // the end of the body: B
        return 0;                     // leaves the function: A
    }
    v}

    What is deferred last runs first. The value of a `return` is known before
    any of it runs, so `return n;` gives 5 and not 4. It is as if this had been
    written:

    {v
    while (n > 0) {
        if (n == 3) { n -= 1; break; }
        if (n == 5) { auto result = n; n -= 1; close_it(file); return result; }
        n -= 1;
    }
    close_it(file);
    return 0;
    v}

    {1 Why it is checked at each exit}

    What is known differs from exit to exit, so one deferred statement can be
    right at one and wrong at another:

    {v
    int f(bool early) {
        int x;
        defer x += 1;
        if (early) {
            return 0;       // x may have no value
        }
        x = 1;
        return x;           // x has a value
    }
    v}

    The error is where the statement is written, and also shows the exit:

    {v
    error: used variable `x` is possibly uninitialized
      3 |      defer x += 1;
        |            ^ `x` used here but it is possibly uninitialized
      4 |      if (early) {
      5 |          return 0;
        |          --------- the deferred statement runs here
    v}

    {1 How it is used}

    {v
    defer s;          create, which only remembers s
      |
    an exit           run, which checks s with what is known there
    an exit           run
      |
    end of block      run, if control gets there, and then conclude,
                      which reports what the runs found
    v} *)

type t

val create : State.t -> (unit -> Typed.stmt list) -> t
(** [create st check] is for a `defer` that control reaches here. [check ()]
    checks its statement at the point where [st.flow] is, and gives the result.
    [create] does not call it, but remembers what is known now. *)

val run : State.t -> at:Source.Span.t option -> t list -> Typed.stmt list
(** [run st ~at deferred] is what runs at an exit that leaves the blocks of all
    of [deferred], in the order of the list, which is the last one deferred
    first. It is empty if control cannot get here.

    [at] is what leaves the block: the `return`, or the closing brace. It is
    [None] if there is nothing to show for it. What is wrong is not reported
    yet. *)

val conclude : State.t -> t -> unit
(** [conclude st deferred] is for after the last exit. It reports what is wrong
    with the statement:

    - An error is reported once, also if several exits have it.
    - If it is wrong only because of how the block is left, the error shows the
      first exit where it is.
    - A warning is reported only if every exit has it. A `??` in the statement
      can be unnecessary at one exit and needed at another.
    - A statement that never runs is checked as if it ran where the `defer` is.
*)
