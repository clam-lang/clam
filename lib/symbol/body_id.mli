(** Which struct, union, enum or enum union this is. Each body that is written
    is a type of its own, so a type is known by the place of its body:

    {v
    type Point = struct { int x; int y; };
                 ^ offset 13
    type Size = struct { int x; int y; };
                ^ offset 51
    type Pixel = Point;
    v}

    `Point` and `Size` have the same members and are two types, as they have two
    bodies. `Pixel` has no body. It is another name for the type at offset 13.

    A struct of a C header is known by its {!C_key.record} instead, as `struct
    stat` is one type in every import.

    The name is only for messages, and can be missing, as for a `struct` that is
    written in the declaration of a variable.

    {1 Bodies in a module type}

    A body in a module type is written once, but each instance of the module
    type has another type for it (see {!Instance_id}):

    {v
    module type Ord {
        type Key;
        type Pair = struct { Key* first; Key* second; };
    }
    module type Ints = Ord<Key = int>;
    module type Longs = Ord<Key = long>;
    v}

    {v
                  offset of the body    instance
    Pair of Ord        the same         None
    Pair of Ints       the same         the one that Ints made
    Pair of Longs      the same         the one that Longs made
    v}

    {1 Bodies in a functor}

    A body in a functor is another type for other arguments, so it also has the
    {!Application}. It keeps its instance, as the body of a functor can have
    several modules with one module type:

    {v
    module cell(elem : Ord) {
        module first : Ord = elem;
        module second : Ord = elem;
    }
    module a = cell(ids);

                          instance        application
    Pair of cell::first   first           None
    Pair of a::first      first           cell(ids)
    Pair of a::second     second          cell(ids)
    v} *)

(** The file of the module that the body is in. `shape.clmi` and `shape.clm` are
    one module, and both can have a body at offset 13. *)
type origin = Origin.t = Interface | Implementation

(** Where the body is written: outside of functions, or in one, such as the body
    of a `constexpr` function in the `.clmi`. Each is in one of the two files.
*)
type place = Top_level of origin | In_function of origin

type written = { place : place; start : Source.Offset.t }
(** A body of Clam: the first token, such as `struct`, is at the offset [start]
    of the file that [place] is in. *)

(** Where the body is. *)
type position =
  | Written of written  (** in Clam *)
  | C_declaration of C_key.record
      (** in a C header, by what makes it the same in every import *)

type t

val make :
  ?owner:Owner.t ->
  ?header:Header_id.t ->
  Module_id.t ->
  place ->
  start:Source.Offset.t ->
  name:string option ->
  t
(** [make ?owner ?header module_id place ~start ~name] is the body whose first
    token, such as `struct`, is at the offset [start] of the file of [module_id]
    that [place] is in. [name] is the one that a `type` gives it. [owner] is
    [Module_type] for a body in a module type, and [In_file []] if it is left
    out. [header] is the C header that the body is in, if a message is to name
    it. *)

val of_c : ?header:Header_id.t -> C_key.record -> name:string option -> t
(** [of_c ?header record ~name] is the struct or union of a C header with this
    key, in {!Module_id.c}. It is the same in every check that reads it,
    whatever was read before it. [name] and [header] are as for {!make}. *)

val instantiate : t -> Instance_id.t -> owner:Owner.t -> t
(** [instantiate t instance ~owner] is the type that [instance] has for [t], a
    body in the module type that it was made from. Its [module_id] is the one
    that made the instance, and its [owner] is [owner]. The other parts stay
    those of [t], also where [t] is of an instance itself. *)

val apply : t -> Application.t -> t
(** [apply t application] is the type that a module which [application] makes
    has for [t], a body in the functor. It belongs to the module of the functor.
    If [t] is of an application already, that is replaced. *)

val application : t -> Application.t option
(** [application t] is the application that the type is from, if {!apply} made
    it. *)

val unapply : t -> (Application.t * t) option
(** [unapply t] is the application that the type is from, with the body in the
    functor that {!apply} was given. It is [None] if the type is of no
    application. *)

val module_id : t -> Module_id.t
(** [module_id t] is the module that the type belongs to. For one of an
    instance, it is the module that made the instance, and the body can be
    written in another. *)

val file : t -> Named_file.t
(** [file t] is the file that a message says the type is from. It is the module,
    but for a struct of a C header that has no tag:

    {v
    typedef struct { int value; } Item;     in item.h      <item.h>
    struct point { int x; int y; };         in any header  <C>
    v}

    Two headers can each have an `Item`, and these are two types. A tag is one
    type for all headers. *)

val position : t -> position
(** [position t] is where the body is: where it is written, or its key in C. *)

val owner : t -> Owner.t
(** [owner t] is what the type belongs to, inside its module. For `Pair` above
    it is [Module_type], in `Ord` and in both instances. [Lower] leaves such a
    type out of Core. *)

val instance : t -> Instance_id.t option
(** [instance t] is the instance that the type is from, or [None] if it is from
    none, as every type that [make] gives. *)

val name : t -> string option
(** [name t] is the name that a `type` gives the body. It is for messages, and
    for `Matching`, which compares the types of two modules by name. *)

val equal : t -> t -> bool
(** [equal a b] is whether [a] and [b] are one type: whether their module,
    position, instance and application are the same. The name, the header and
    the rest of the owner do not count. *)

val compare : t -> t -> int
(** [compare a b] orders the types of one module by their place, as the
    constructors of {!place} and of {!origin} are, and then by their offset. A
    struct of C comes after those, in the order of {!C_key.compare_record}. So
    what another module can see comes before what only the module itself knows.
*)

module Map : Map.S with type key = t
module Set : Set.S with type elt = t
