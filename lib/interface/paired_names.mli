(** What the names of a module type or a functor became in an instance of it,
    found without a search through the modules inside.

    {v
    module box(elem : Any) {
        module one { type Held = struct { elem::Key key; }; }
        module two { type Held = struct { elem::Key key; }; }
    }
    module a = box(ints);

    one::Held   ---->   a::one::Held
    two::Held   ---->   a::two::Held
    v}

    {!Interface} asks this for each type of an instance. A body can have
    thousands of modules in it, so it must not look at all of them each time. *)

type t

val create : ?around:t -> Modules.paired list -> t
(** [create ~around pairs] knows the names in [pairs], where each [declared] is
    in the base and [other] is that of the instance. For a module type in the
    base, [around] has the names of what it is in. *)

val pairs : t -> Modules.paired list
(** [pairs t] is what [t] was made from, without those [around] it. *)

val counterpart : t -> Symbol.t -> Symbol.t option
(** [counterpart t symbol] is what [symbol] of the base is in the instance. It
    is also found if it is one [around]. *)

val path : t -> Symbol.t -> string list option
(** [path t symbol] is where the module of the instance is that has [symbol], as
    [["one"]] for `a::one::Held`. Those [around] are not looked at. *)

val with_body : t -> Symbol.Body_id.t -> Modules.paired option
(** [with_body t id] is the pair whose [declared] module has the struct, union,
    enum or enum union [id], also if it is one [around]. *)
