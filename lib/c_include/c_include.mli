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
  name : string;  (** of a function, a variable or a macro *)
  params : string list;  (** the types of a function's, as C writes them *)
  meaning : meaning;
}
(** Something that a header declares or defines. *)

(** What the name has to mean in a C file that uses it. *)
and meaning =
  | One_in_program  (** a function or variable that is not `static` *)
  | Static_at of place
      (** a `static` one, which another header can define differently *)
  | Expands_to of { text : string; uses : (string * place) list }
      (** a macro, with no macro left in the text, and where the `static`
          functions and variables in it are defined *)

and place = { file : Path.t; offset : int }
(** Where a header has something. *)

val imports : entity list -> t list
(** What they need, each once, in the order they are first needed. *)

val dialect : string list
(** The C compiler's options for the C that headers are read as and a module
    becomes, which must be the same. With [-std=c23] alone, glibc declares only
    what ISO C has. *)
