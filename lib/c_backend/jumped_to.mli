(** Finds the labels that the C of a function needs.

    In Core every loop and every named block has a label. Not every one is left
    with a [Break]. Here each case of the `switch` returns, so nothing jumps to
    the end of it:

    {v
    int pick(Side side) {
        switch (side) {
            case .left: return 1;
            case .right: return 2;
        }
    }
    v}

    A label there would be the last thing in the C of `pick`. GCC then takes the
    end of the function for one that can be reached, at `-O0` with the address
    sanitizer, and warns that nothing is returned. *)

type t

val in_body : Core.stmt list -> t
(** [in_body body] is what each [Break] and each [Switch] in [body] jumps to,
    also in the blocks inside. *)

val mem : Core.label -> t -> bool
(** [mem label jumped_to] is whether something jumps to [label]. *)
