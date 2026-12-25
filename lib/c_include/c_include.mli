(** The C headers of one import, and what a module's C uses of them. *)

type t = {
  directory : Path.t;  (** where a name with no brackets is looked up first *)
  names : string list;  (** in the order they are included *)
  defines : string list;
      (** macros defined before them, each as `-D` takes it: `NAME`,
          `NAME=VALUE` or `NAME(x)=VALUE` *)
}

val include_lines : t -> string
(** C that is in the directory and includes them, with the lines that define the
    macros. *)

val include_all : root:Path.t -> t list -> string
(** The same for C that is in another directory and for several imports of a
    program, in order. [root] is what the directories are relative to. *)

type entity = {
  headers : t;  (** what has to be included for it *)
  text : string;
      (** the name of a function or a variable, or the expression that a macro
          stands for *)
  params : string list;  (** the types of a function's, as C writes them *)
  place : place option;  (** of one that is not the same in every C file *)
}
(** Something that a header declares or defines. *)

and place = { file : Path.t; offset : int }
(** Where a header has something. *)

val imports : entity list -> t list
(** What they need, each once, in the order they are first needed. *)

val dialect : string list
(** The C compiler's options for the C that headers are read as and a module
    becomes, which must be the same. With [-std=c23] alone, glibc declares only
    what ISO C has. *)
