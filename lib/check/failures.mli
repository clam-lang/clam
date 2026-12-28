(** Operations that fail each time they are evaluated.

    A division by zero is a check that stops the program when it runs. If the
    zero is written in the program, there is no need to wait for that:

    {v
    int f(int x) {
        int[4] xs = {};
        int a = x << 40;           // this shifts by a count out of range
        int b = xs[4];             // this is out of bounds
        int c = (1 / 0) + 1;       // this divides by zero
        x /= 0;                    // this divides by zero
        return x + 2147483647;     // depends on x: a check when it runs
    }
    v}

    Each of the first four gets this error, with the comment as its label:

    {v error: this operation will fail at run time v}

    Only the operation that fails is reported, and not what it is a part of: the
    `+` in the line of `c` has no value either, but because of the `/`.

    This looks at the typed tree of a whole function, when it is checked. *)

type t = { at : Source.Span.t; undefined : Constant.undefined }
(** The operator that fails, and why. *)

val in_function : Typed.fn -> t list
(** [in_function f] is each operation in [f] that fails whenever it is
    evaluated, in the order of the source.

    Code that a constant condition leaves out is not looked at. This is
    accepted:

    {v
    type Word = enum { Bits = 32 };
    int high(int x) {
        return (int)(Bits) == 64 ? x >> 40 : 0;
    }
    v} *)
