(** The C variables that hold the names of source files, for the message of a
    check that fails.

    {v
    static const char* clam_file = "main.clm";
    ...
        int clam_2_tmp = clam_add_int(clam_0_n, 1, clam_file, 4, 14);
    v}

    If the functions of one C file are from several, the first one is
    `clam_file` and the next ones are `clam_file_2` and `clam_file_3`. *)

type t

val of_functions : Core.fn list -> t
(** [of_functions functions] has a name for the file of each of [functions]. *)

val find : Path.t -> t -> string
(** [find file names] is the variable with the name of [file]. It raises
    [Not_found] if none of the functions is from [file]. *)

val bindings : t -> (Path.t * string) list
(** [bindings names] is each file with its variable. *)
