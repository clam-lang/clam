(** A definition: the module that holds it and its index there. The name is only
    for people. *)

module Module_id = Module_id
module Struct_id = Struct_id

type t

val make : Module_id.t -> index:int -> string -> t
val module_ : t -> Module_id.t
val index : t -> int
val name : t -> string
val equal : t -> t -> bool
val compare : t -> t -> int

val pp : Format.formatter -> t -> unit
(** The name and the index: [add#0]. *)

module Map : Map.S with type key = t
module Set : Set.S with type elt = t
