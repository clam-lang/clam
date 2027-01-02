(** Checks that the C files of one program agree on its structs, functions and
    variables.

    Each file has a definition of the structs that it uses, and a declaration of
    the functions and variables, and no C compiler sees two files at once. If
    two of them differ, the program links and is wrong:

    {v
    main.c      struct clam_lib_Total { int clam_n; };
    lib.c       struct clam_lib_Total { long clam_n; };

    main.c      extern int clam_lib_seen(struct clam_lib_Total* );
    lib.c       int clam_lib_seen(int* clam_0_total)
    v} *)

val disagreements : string list -> string list
(** [disagreements files] is, for each struct, union, type with another
    alignment, function or variable that two of the C files with the texts
    [files] give differently, the line of each, without the names of the
    parameters. It is empty if the files agree. A file that only declares a
    struct says nothing about it.

    Of the type of a function, the alignment of what a pointer points to is not
    compared, as C has one type for both. One file can have the type that a
    module type gives a function, and the other that of the function itself.

    A function that is declared for C, with a `CLAM_SYMBOL`, is not compared.
    Its type is what the program says in each file. *)
