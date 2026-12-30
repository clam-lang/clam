(** Which part of the source each line of its generated C was made from.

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

    Clang warns about line 43. [find ~line:43] is `fmt.clm` and the span of the
    call of `c::printf`, so that is where the warning is drawn. *)

type t

type place = { file : Path.t; span : Source.Span.t }
(** The part [span] of the `.clm` at [file]. *)

val empty : t

val add : line:int -> place -> t -> t
(** [add ~line place map] is [map] with [place] as what [line] of the C was made
    from. Lines are counted from 1. *)

val find : line:int -> t -> place option
(** [find ~line map] is the part of the source that [line] of the C was made
    from. It is [None] for a line that no part of the source asks for, such as
    an included header or the declaration of a type. *)
