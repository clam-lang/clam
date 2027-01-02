(** What a type of a parameter in the `.clmi` is for the body of the functor in
    the `.clm`, whose own parameter can ask for less.

    {v
    // coll.clmi
    module type Entry {
        type Key;
        type Point = struct { int x; int y; };
        type Lines = struct { int from; int to; }[2];
    }
    module table(entry : Entry) : {
        type Item = struct {
            entry::Key* key;
            entry::Point at;
            entry::Lines lines;
        };
    };

    // coll.clm
    module table(e : { type Key; type Point; type Lines; }) { }
    v}

    The body has the `Item` of the `.clmi`, and its members are what the
    definition calls them:

    {v
    in the interface             in the body
    entry::Key*                  e::Key*
    entry::Point, a struct       e::Point, which is abstract there
    struct { ... }[2]            e::Lines: the struct in it has no name
    v}

    So a type is looked for from the outside in. A part that the definition has
    under its own name is that. If a part has none, as the struct in `Lines`,
    the whole type that it is in can still have one. *)

type t = {
  loaded : Modules.Loaded.t;  (** the files that the module reaches *)
  pairs : Modules.paired list;
      (** each parameter of the interface with that of the definition *)
  type_of : Symbol.t -> Ty.slot;  (** what a `type` of either stands for *)
  body_of : Symbol.Body_id.t -> Symbol.Body_id.t option;
      (** what a struct or an enum of the interface's parameter is in the
          definition's, if that has a struct or an enum there too *)
}

(** What a parameter in the `.clmi` has that types are made of. *)
type part = Abstract_type of Symbol.t | Body of Symbol.Body_id.t

type found =
  | Same_parts
      (** It is made of the same as before, once each part in it is replaced. *)
  | Type of Ty.slot  (** This stands for the whole type. *)
  | Missing of part
      (** The type is this [part], and the definition does not ask for it. *)

val find : t -> Ty.t -> found
(** [find t ty] is what [ty], a type that the interface writes, is in the body
    of the definition. It is only [Missing] for a type that is of the parameter
    itself: what is in a pointer or an array has to be looked for on its own. *)

val name : t -> part -> Symbol.t
(** [name t part] is the type of the interface's parameter that has [part]:
    `Lines` for the struct in it. It raises if [t] does not have the parameter
    that [part] is of. *)
