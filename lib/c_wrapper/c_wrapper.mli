(** C functions that reach what a header has no symbol for: a macro, or a
    function that the header itself defines. *)

type headers = {
  directory : string;  (** where a name with no brackets is looked up first *)
  names : string list;  (** in the order they are included *)
  defines : string list;
      (** macros defined before them, each as `-D` takes it: `NAME`,
          `NAME=VALUE` or `NAME(x)=VALUE` *)
}

val include_lines : headers -> string
(** With the lines that define the macros. *)

type t = private {
  headers : headers;  (** what the code is written after *)
  symbol : string;  (** the function's name *)
  code : string;  (** its definition, on one line *)
}

val make : headers -> name:string -> code:(symbol:string -> string) -> t
(** The symbol is of the [name], for people, and differs when the headers or the
    code do. *)

val sources : root:string -> t list -> string list
(** The C files that define these, each once. [root] is what the directories are
    relative to. *)

val dialect : string list
(** The C compiler's options for the C that headers are read as and wrappers are
    compiled as, which must be the same. With [-std=c23] alone, glibc declares
    only what ISO C has. *)
