(** The C compiler that Clam works with: which program it is, and where it looks
    for C headers.

    `clam` compiles and links the C of a program with it. `clamc` and the
    language server only ask it for the directories of headers such as
    `<stdio.h>`, which libclang does not know.

    {v
    clam run main.clm                                `clang` on the PATH
    CLAM_CC=clang-22 clam run main.clm               another one, by its name
    CLAM_CC=/opt/llvm/bin/clang clam run main.clm    or by its path
    v}

    It is read from the environment once, in the program that the user starts,
    and is a value from there on. *)

type t

val clang : t
(** What is used if nothing else is asked for: the `clang` on the `PATH`. It is
    not `cc`, which is another compiler on most Linux systems. *)

val of_environment : unit -> t
(** [of_environment ()] is the program that `CLAM_CC` names, or {!clang} if that
    is not set or is empty. All of the text is one name or one path: it has no
    options in it, and `/opt/my llvm/clang` needs no quotes. What has a slash is
    a path. A relative one is from the working directory of now, and stays right
    in another one. *)

val find : t -> (unit, string) result
(** [find t] is whether the program is there. The error says so, and that the
    name is from `CLAM_CC` if it is:

    {v
    `clang` is not on the PATH
    `clang-99`, which `CLAM_CC` asks for, is not on the PATH
    `/opt/clang`, which `CLAM_CC` asks for, is not a program
    v} *)

val name : t -> string
(** [name t] is the name or the path of the program, for a command line. *)

val to_environment : t -> (string * string) option
(** [to_environment t] is the variable to set, with its value, for another
    program to have [t] from {!of_environment}. It is [None] for {!clang}. *)

type header_directories = (Path.t list, string) result Lazy.t
(** Where the compiler looks for headers by itself, or why that is not known. It
    is only asked when a header is read, as starting it takes longer than
    compiling a small module. *)

val header_directories : t -> header_directories
(** [header_directories t] is the directories that [t] lists when it is run with
    `-E -v`, without those that don't exist. *)
