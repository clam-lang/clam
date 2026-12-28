(** Core with other types, bodies or globals in it.

    To give a program [int] for an abstract type, everything that can have a
    type in it has to be gone through: variables, statements, constants and so
    on. That is done here, once. A [mapper] says only what to put for what. *)

type mapper = {
  abstract : Symbol.t -> Core.ty;  (** what to put for an abstract type *)
  body : Symbol.Body_id.t -> Symbol.Body_id.t;
      (** which struct, union or enum union to put for one *)
  global : Core.global -> Core.global;
      (** which function or variable to put where one is used *)
}
(** For one that stays as it is, the function returns the same one. What
    [abstract] returns is not gone through again. *)

val ty : mapper -> Core.ty -> Core.ty
val import : mapper -> Core.import -> Core.import

(** What is defined keeps its own name, and only what is in it changes. *)

val adt : mapper -> Core.adt -> Core.adt
val variable : mapper -> Core.variable -> Core.variable
val fn : mapper -> Core.fn -> Core.fn
