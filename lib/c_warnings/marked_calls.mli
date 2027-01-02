(** Finds the calls of a C function that its header warns of.

    {v
    // old.h
    __attribute__((warning("careful"))) int f(int n);

    // main.clm
    module old = #include "old.h";
    int main() {
        return old::f(1);          this call, with "careful"
    }
    v}

    Clang does not warn of such a call until it makes the machine code, and it
    is only asked to read the C. So the calls are looked for in Core, where each
    functor is applied: a call of `by::f` in its body is one of `old::f` there.
    A call through a pointer is not found, and clang does not warn of it either.
*)

val find : Core.t -> (Source_map.place * string) list
(** [find core] is the calls in [core], each with the text of the header. *)
