(** The types that C needs a declaration of before a module's code. *)

type t =
  | Struct of Core.struct_
  | Opaque of Symbol.Body_id.t
      (** a struct of C's whose members are not known, which is only pointed to
      *)
  | Abstract of Symbol.t
      (** of another module, which is a struct in C whatever it is there *)
  | Array of { element : Core.ty; length : int }
  | Slice of Core.ty

val used : Core.t -> t list
(** Those in a module, each after the ones it has in it by value. *)
