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
module Set : Set.S with type elt = t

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

val describe : t -> string
(** [describe headers] names the [headers] in a message, each with its
    directory: [`ui/shape.h`, `<stdio.h>`]. *)

val equal : t -> t -> bool

(** Something that a header declares `static`, by its name. Each C file that
    includes the header has its own. *)
type static = Static_variable of string | Static_function of string

type use =
  | Value of string  (** a function, a variable or a macro, by its name *)
  | Type of string  (** a type as C writes it: `struct point` *)

type enum = {
  written : string;  (** as C can write it after the header: `enum color` *)
  integer : Integer.t;
      (** the integer type that is compatible with it: [unsigned int] here *)
}
(** An enum of a header with the type that we write in its place. *)

type extended_float = {
  name : string;  (** `_Float32` *)
  arguments_as : string option list;
      (** for each parameter, the type that the C casts its argument to, if it
          needs one: [None] and `typeof(_Float32)*` *)
}
(** What the C has to know of a function that is declared with a type such as
    `_Float32`, as `_Float32 modff32(_Float32 x, _Float32* whole);`. See
    `lib/c_headers/extended_floats.mli`. *)

type entity = {
  headers : t;  (** what has to be included for it *)
  use : use;
  static : static option;
      (** what the use of this one from two C files would mix up, if there is
          such a thing: a variable that can change, or a function that is not
          `inline`. It is not always this one itself, as a macro can use it. See
          `lib/c_headers/own_copies.mli`. *)
  only_called : string option;
      (** the C type of a function that no type of Clam has, so that it can be
          called and not be a value: `int (int) __attribute__((ms_abi))` *)
  call_warning : string option;
      (** what a call of this function is warned of with. It is "careful" for
          one with `__attribute__((warning("careful")))`. *)
  enums : enum list;
      (** those in the type of a value, and in the members of a struct. One that
          C has no way to write is left out. *)
  extended_float : extended_float option;
      (** for a function that is declared with such a type *)
}
(** Something of a header that the C of a module names. *)

type layout = {
  size : int;  (** in bytes *)
  alignment : int;  (** in bytes *)
  offsets : int list;  (** where each member starts, in bits *)
}
(** How the C compiler lays out a struct or a union. For
    [struct { char c; int n; }] the size is 8, the alignment 4, and the offsets
    are 0 and 32. *)

val equal_layout : layout -> layout -> bool

type struct_ = {
  written : string option;
      (** the type as C can write it after the header: `struct point`, or `Size`
          for a typedef. For one with no name it leads there from something that
          has one: [typeof_unqual((( *(struct shape* )0)).corner)]. An anonymous
          member has a type that C can't write. *)
  members : string option list;
      (** the name of each member, in order. An anonymous one has none, and a
          bit-field that is only padding is left out. *)
}
(** A struct or a union of a header. *)

val has_tag : string -> bool
(** [has_tag written] is whether [written] is `struct point` or `union value`,
    which C lets us declare again, and not a typedef or a `typeof`. *)

type place = { file : Path.t; offset : Source.Offset.t }
(** Where a header has something. *)

val imports : entity list -> t list
(** [imports entities] is the headers that [entities] need, each import once, in
    the order in which they are first needed. *)

val compiler : string
(** The program that compiles the C that we generate, and that knows where the
    headers of C are: `clang`. It is not `clang`, which is another compiler on
    most Linux systems. *)

val dialect : string list
(** The options that say which C this is. The headers are read with them, and
    the C of a module is compiled with them, as a header can declare other
    things for another C. With [-std=c23] alone, glibc declares only what ISO C
    has, so [-D_DEFAULT_SOURCE] asks for the rest. *)
