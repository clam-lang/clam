(** Checks that the C files of one program agree on its structs.

    Each file has a definition of every struct that it uses, and no C compiler
    sees two files at once. If they differ, the program links and reads the
    wrong bytes:

    {v
    main.c      struct clam_lib_Total { int clam_n; };
    lib.c       struct clam_lib_Total { long clam_n; };
    v} *)

val disagreements : string list -> string list
(** [disagreements files] is, for each struct or union that two of the C files
    with the texts [files] define differently, its definitions, one on each
    line. It is empty if the files agree.

    What a pointer points to is not compared, as it does not change the struct.
    A file that had to read `lib.clm` can have `int* clam_0` where another one
    only knows the abstract type, as `struct clam_lib_Num* clam_0`. *)
