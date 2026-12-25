(** Which struct or enum this is: the place of its body in the source, since
    each body is a type of its own. The name is only for people. *)

(** The file of the module that the body is in. *)
type origin = Interface | Implementation

type t

val make : Module_id.t -> origin -> start:int -> name:string option -> t
(** [start] is the offset of the body, and [name] the one a [type] gives it. *)

val module_ : t -> Module_id.t
val origin : t -> origin
val start : t -> int
val name : t -> string option
val equal : t -> t -> bool
val compare : t -> t -> int

module Map : Map.S with type key = t
module Set : Set.S with type elt = t
