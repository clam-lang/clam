(** Which part of a module each line of its generated C was made from.

    Clang is run on the C to find mistakes that this compiler doesn't look for.
    What it finds is at a line of the C, and has to be shown at a place in the
    Clam:

    {v
    fmt.clm                             the C made from it
    ----------------------------------  ---------------------------------------
    module c = #include "<stdio.h>";
    int main() {
        long count = 1;                 42  clam_0_count = 1L;
        c::printf(c"%d\n", count);      43  (printf)(..., clam_0_count);
        return 0;                       44  return 0;
    }
    v}

    Clang warns about line 43. [find ~line:43] is the span of the call of
    `c::printf`, so that is where the warning is drawn. *)

type t

val empty : t

val add : line:int -> Source.Span.t -> t -> t
(** [add ~line span map] is [map] with [span] as what [line] of the C was made
    from. Lines are counted from 1. *)

val find : line:int -> t -> Source.Span.t option
(** [find ~line map] is the part of the module that [line] of the C was made
    from. It is [None] for a line that no part of the module asks for, such as
    an included header or the declaration of a type. *)
