(** The typedefs of C headers that give a type another alignment, for an error
    that names one. After

    {v
    typedef struct desc desc_t __attribute__((aligned(16)));    in a C header
    v}

    an error about a pointer to a [struct desc] that has to be at a multiple of
    16 can say: declare what it points to as a `desc_t`. *)

type t

val among : Ty.slot Symbol.Map.t -> t
(** [among types] is those among the named types [types]. A name of Clam is left
    out, as for [type Mine = desc_t;], so the types of the headers are enough
    while a file is still read. It goes through all of [types] when {!find} is
    first called, and not before. *)

val find : t -> Ty.slot -> string option
(** [find t slot] is the name of a typedef for the type of [slot] with the
    alignment of [slot], such as `desc_t`. *)
