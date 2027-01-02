(** Whether the body of a functor can inherit what the `.clmi` defines.

    {v
    // coll.clmi
    module type Ord { type Key; type Extra; }
    module cell(elem : Ord) : {
        type Pair = struct { elem::Key key; elem::Extra extra; };
        Pair* only();
    };

    // coll.clm
    module cell(e : { type Key; }) { ... }
    v}

    The body has the `Pair` of the `.clmi`, with `e::Key` for `elem::Key`. But
    `e` asks for less than `elem`, and has nothing for `elem::Extra`. In
    `coll.clm`, [cell(only_key)] is right for an `only_key` with nothing but a
    `Key`, and nobody could say what the `extra` of its `Pair` is.

    A functor whose definition writes a module type of its own inherits nothing
    from the `.clmi`, so this is not for it. *)

type known = {
  loaded : Modules.Loaded.t;  (** the files that the module reaches *)
  type_of : Symbol.t -> Ty.slot;  (** what a `type` stands for *)
  value : Symbol.t -> Interface_intf.Types.value option;
  structs : Ty.structs;
  types_of_definition : Modules.paired list -> Parameter_types.t;
      (** given each parameter of the interface with that of the definition *)
}

val check :
  known ->
  inherited:Modules.t ->
  Modules.functor_definition ->
  Source.Diagnostic.t list
(** [check known ~inherited definition] is an error for each type of a parameter
    that the body needs for what it inherits, and that the definition does not
    ask for. [inherited] is the instance of the `.clmi`'s module type that the
    body starts from. The error is at the parameter:

    {v error: parameter `e` does not ask for `Extra`, which the body needs v} *)
