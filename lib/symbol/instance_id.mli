(** Which instance of a module type this is. Each `S<N = T>` and each `module m
    : S = a;` that is written makes one, with types of its own:

    {v
    module type Ord {
        type Key;
        type Pair = struct { Key* first; Key* second; };
    }
    module type A = Ord<Key = int>;     // an instance
    module type B = Ord<Key = int>;     // another one
    module type C = B;                  // none: C is B
    v}

    So the `Pair` of `A` is not the `Pair` of `B`, though both have two `int*`.
*)

type t

val make : Module_id.t -> index:int -> t
(** [make module_id ~index] is an instance that is made in [module_id]. No other
    instance or symbol of [module_id] can have this [index]. *)

val module_id : t -> Module_id.t
(** [module_id t] is the module that made the instance, by writing `S<N = T>` or
    `module m : S = a;`. The module type `S` can be from another module. *)

val equal : t -> t -> bool

val compare : t -> t -> int
(** [compare a b] orders instances by module. In one module, those that are made
    first come first, which [Elaborate.finish] relies on. *)

module Set : Set.S with type elt = t
module Map : Map.S with type key = t
