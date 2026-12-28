(** A definition: the file module that holds it and its index there. The name is
    only for people. *)

module Module_id = Module_id
module Instance_id = Instance_id
module Body_id = Body_id
module Owner = Owner

type t

val make : ?owner:Owner.t -> Module_id.t -> index:int -> string -> t
val module_id : t -> Module_id.t
val owner : t -> Owner.t
val name : t -> string
val equal : t -> t -> bool
val compare : t -> t -> int

val pp : Format.formatter -> t -> unit
(** The name and the index: [add#0]. *)

module Map : Map.S with type key = t
module Set : Set.S with type elt = t
