(** The C headers that a module includes, and which of their names its C uses.

    This library only holds and writes these. {!C_headers} reads the headers. *)

type t = {
  directory : Path.t;  (** where a name with no brackets is looked up first *)
  names : string list;
      (** in the order they are included: [point.h], or [<stdio.h>] with its
          brackets *)
  defines : string list;
      (** macros defined before them, each as `-D` takes it: `NAME`,
          `NAME=VALUE` or `NAME(x)=VALUE` *)
}
(** The headers of one import, such as `module c = #include("shape.h",
    "<stdio.h>");`. *)

module Map : Map.S with type key = t

val include_lines : t -> string
(** [include_lines headers] is C that includes [headers], for a file that is in
    their [directory]. With `-D DEBUG -D SIZE=4`, the import above gives

    {v
    #define DEBUG 1
    #define SIZE 4
    #include "shape.h"
    #include <stdio.h>
    v} *)

val include_all : root:Path.t -> t list -> string
(** [include_all ~root imports] is C that includes the headers of all the
    [imports] of a module, in order. It is for the C that we generate, which is
    in another directory than the headers. So a header with no brackets is
    included by its full path if it is there, and else by its name, for the `-I`
    directories:

    {v
    #if __has_include("/home/me/project/shape.h")
    #include "/home/me/project/shape.h"
    #else
    #include "shape.h"
    #endif
    #include <stdio.h>
    v}

    [root] is what the directories of [imports] are relative to:
    `/home/me/project` here. The macros are defined once, as every import of a
    program has the same ones. *)

type entity = {
  headers : t;  (** what has to be included for it *)
  name : string;  (** of a function, a variable or a macro *)
  params : string list;
      (** the types of a function's parameters, as C writes them, and empty for
          anything else *)
  meaning : meaning;
}
(** Something of a header that the C of a module names. *)

(** What the name has to mean in the C file that uses it.

    Each import is read alone, and a C file can include several. So this is what
    {!C_headers.check_compatible} compares. *)
and meaning =
  | One_in_program
      (** a function or variable that is not `static`. The linker sees to it
          that there is only one. *)
  | Static_at of place
      (** a `static` one, which is defined there. Another header can have a
          different one with the same name. *)
  | Expands_to of { text : string; uses : (string * place) list }
      (** a macro. [text] is what it expands to, with no macro left in it, as
          `(tick(), 3)`. [uses] are the `static` functions and variables in it,
          each with where it is defined. *)

and place = { file : Path.t; offset : int }
(** Where a header has something, with [offset] in bytes from its start. *)

val imports : entity list -> t list
(** [imports entities] is the headers that [entities] need, each import once, in
    the order in which they are first needed. *)

val dialect : string list
(** The options that say which C this is. The headers are read with them, and
    the C of a module is compiled with them, as a header can declare other
    things for another C. With [-std=c23] alone, glibc declares only what ISO C
    has, so [-D_DEFAULT_SOURCE] asks for the rest. *)
