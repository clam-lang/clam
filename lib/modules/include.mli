(** What an [#include] names. *)

type t =
  | Module of string  (** ["tcp"], relative to the including file *)
  | System_module of string  (** ["<std/io>"], without the brackets *)
  | C_headers of string list  (** with any brackets *)
  | Source_extension of string  (** a name ending in [.clm] or [.clmi] *)
  | Several_modules  (** more than one name, not all of them C headers *)
  | Malformed  (** an argument that is not a plain string, or none *)

val is_include : Ast.expr_macro -> bool
val of_macro : Ast.expr_macro -> t
