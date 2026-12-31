(** What an `#include` names, from its text alone. Whether there is such a file
    is not looked at.

    The extension decides. A name without one is a module, and any other but
    `.clm` and `.clmi` is a C header:

    {v
    #include "tcp"                       Module (Beside "tcp")
    #include "net/tcp"                   Module (Beside "net/tcp")
    #include "<std/io>"                  Module (In_include_paths "std/io")
    #include "geo.h"                     C_headers ["geo.h"]
    #include("<stdio.h>", "geo.h")       C_headers ["<stdio.h>"; "geo.h"]
    #include "tcp.clmi"                  Source_extension ".clmi"
    #include("tcp", "udp")               Several_modules
    #include(1)                          Malformed
    v} *)

type t =
  | Module of Module_contents_intf.Types.module_name  (** a module of Clam *)
  | C_headers of string list
      (** as they are written, with the brackets if there are any *)
  | Source_extension of string
      (** A name ending in `.clm` or `.clmi`, which has to be left out. This is
          the extension. *)
  | Several_modules  (** more than one name, not all of them C headers *)
  | Malformed  (** an argument that is not a plain string, or none *)

val is_include : Ast.expr_macro -> bool
(** [is_include macro] is whether [macro] is an `#include`. *)

val of_macro : Ast.expr_macro -> t
(** [of_macro macro] is what [macro] names, if it is an `#include`. *)
