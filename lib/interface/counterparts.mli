(** What each type that a `.clmi` declares in a module is in the `.clm`.

    {v
    // lib.clmi
    module s : { type Point = struct { int x; }; type Item; };

    // lib.clm
    module s = shape;

    s::Point        shape::Point, and the struct is that of shape
    s::Item         shape::Item
    v}

    {!Defined_modules} has one of these for the modules that a `.clm` defines,
    and {!Defined_functors} one for what its functors make. *)

type t

val create : Modules.paired list -> types:Ty.slot Symbol.Map.t -> t
(** [create pairs ~types] knows the modules in [pairs], where each [declared] is
    one of the `.clmi` and [other] is what the `.clm` has for it. [types] is
    what the `.clmi` gave for each type. *)

val symbol : t -> Symbol.t -> Symbol.t option
(** [symbol t declared] is what the `.clm` has for [declared]. It is [None] for
    what is not of a declared module. *)

val body :
  t ->
  type_of:(Symbol.t -> Ty.slot) ->
  Symbol.Body_id.t ->
  Symbol.Body_id.t option
(** [body t ~type_of id] is the struct, union, enum or enum union that the
    `.clm` has for [id], or [None] if [id] is not of a declared module.
    [type_of] is asked for the type of a symbol that {!symbol} gave.

    A body with no name is found by the type that it is written in: after
    [type Ref = struct { int x; }*;] on both sides, it is the one that the other
    `Ref` points to. *)

val paired_bodies :
  Ty.slot -> Ty.slot -> (Symbol.Body_id.t * Symbol.Body_id.t) list
(** [paired_bodies a b] is each struct and enum in [a] with the one that is in
    its place in [b], as `Point` with `Size` for a `Point*` and a `Size*`. It
    goes as far as the two types have the same form. *)
