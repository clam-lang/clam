(** What declares a name or has the body of a type, in the file it is from. *)

type t =
  | File
  | Module of string list  (** a module in the file, by its path from there *)
  | Module_type

val path : t -> string list
(** Of the module, which is empty for the others. *)
