(** Which struct or enum this is: the place of its body in the source, since
    each body is a type of its own. One in a module type is a different type
    each time the module type is used, which makes an instance of it. The name
    is only for people. *)

(** The file of the module that the body is in. *)
type origin = Interface | Implementation

type t

val make :
  ?owner:Owner.t ->
  Module_id.t ->
  origin ->
  start:int ->
  name:string option ->
  t
(** [start] is the offset of the body, and [name] the one a [type] gives it. *)

val instantiate : t -> Instance_id.t -> owner:Owner.t -> t
(** The type that an instance of a module type has for this body of the module
    type. *)

val module_id : t -> Module_id.t
val origin : t -> origin
val owner : t -> Owner.t

val instance : t -> Instance_id.t option
(** [None] for a body that is where it is written. *)

val start : t -> int
val name : t -> string option
val equal : t -> t -> bool
val compare : t -> t -> int

module Map : Map.S with type key = t
module Set : Set.S with type elt = t
