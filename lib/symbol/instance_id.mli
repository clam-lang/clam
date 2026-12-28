(** Which instance of a module type this is. Each use of a module type that
    needs types of its own makes one: after

    {v
    module type A = Ord<Key = int>;
    module type B = Ord<Key = int>;
    v}

    there are two, and a struct in [A] is not the one in [B]. *)

type t

val make : Module_id.t -> index:int -> t
(** One that is made in this module. The index is one that no other instance or
    symbol of the module has. *)

val module_id : t -> Module_id.t
val equal : t -> t -> bool

val compare : t -> t -> int
(** In one module, those that are made first come first. *)
