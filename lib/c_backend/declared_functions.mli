(** One declaration in C for each function that a file imports.

    Core can import a function with two types, as two module types can show it
    with two. C has one type for both, but clang goes by the alignment that the
    last declaration gives each parameter, and warns of an argument with less:

    {v
    extern int impl_length(struct desc* d);           its own type
    extern int impl_length(clam_aligned16_desc* d);   as a module type has it

    impl_length(p);      warning, if `p` is a `struct desc*`
    v}

    The second says more than the function asks for. *)

val once : Core.import list -> Core.import list
(** [once imports] is [imports] with one import for each function. Each of its
    parameters is the one that promises the least, so every argument that one of
    the types takes is fine: the first line above. Two types that C does not
    find compatible are both kept. Variables stay as they are. *)
