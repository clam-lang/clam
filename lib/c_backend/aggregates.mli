(** The types that C needs a definition of before a module's code. *)

type t =
  | Struct of Core.struct_
  | Array of { element : Core.ty; length : int }
  | Slice of Core.ty

val used : Core.t -> t list
(** Those in a module, each after the ones it has in it by value. *)
