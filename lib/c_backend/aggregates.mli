(** The types that C needs a declaration of before a module's code. *)

type t =
  | Struct of Core.struct_
  | Incomplete of Core.ty
      (** a struct of C's whose members are not known, or an abstract type of
          another module, which is a struct in C whatever it is there. It is
          only declared. *)
  | Array of { element : Core.ty; length : int }
  | Slice of Core.ty

val used : Core.t -> t list
(** Those in a module, each after the ones it has in it by value. *)
