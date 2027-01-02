(** What a `using` brings into a file.

    {v
    using shape::Point;             the name Point, for shape's Point
    using shape::{Point, area};     two names
    using module shape;             the whole of shape: a name is looked for in
                                    it when nothing else has it
    v}

    A name can stand for a module, a module type and a function or a type, all
    at once, and then all of them are brought in. *)

(** Where the module already has a name, of its own. *)
type earlier =
  | Declared_at of Source.Span.t  (** in this file *)
  | Declared_in of Errors.declared_by
      (** in what has been read before, such as the `.clmi` *)

type taken = {
  entity : string -> earlier option;
  module_ : string -> earlier option;
  module_type : string -> earlier option;
}
(** What the module declares itself. A `using` cannot give another thing one of
    these names:

    {v
    using shape::area;
    int area(int side);      error: the name `area` is declared multiple times
    v} *)

(** A name in the braces of a `using`, or the last of `using shape::Point;`, as
    a path of one name that is found in the module that the `using` takes it
    from, with one thing that it brings in. A name that brings in an entity and
    a module at once, as `inner` after [int inner = 3;] and
    [module inner { int depth = 1; }], is two of these. *)
type name_named =
  | Entity_named of Module_contents.entity Path_lookup.looked_up
      (** `Point` in `using shape::{Point};` *)
  | Module_named of Module_contents.module_ Path_lookup.looked_up
      (** `inner` in `using shape::inner;` *)
  | Module_type_named of Module_contents.t Path_lookup.looked_up
      (** `Ord` in `using shape::Ord;` *)

type brought_in = {
  used : Module_contents.used;
      (** what the `using`s of the module bring in, with this one *)
  diagnostics : Source.Diagnostic.t list;  (** what is wrong with this one *)
  module_path : Module_contents.module_ Path_lookup.looked_up option;
      (** the path of the module that it brings names in from, as it was looked
          up: `shape` in `using shape::Point;` and in `using module shape;`. It
          is [None] if the `using` has no such path. *)
  names_named : name_named list;
      (** each name that it brings in, once for each thing that it brings in and
          that is known *)
}

val bring_in :
  loaded:Module_contents.Loaded.t ->
  taken:taken ->
  first_named:First_named.t ->
  Ast.using_decl ->
  Module_contents.t ->
  brought_in
(** [bring_in ~loaded ~taken ~first_named decl m] is what the `using`s of [m]
    bring in, with [decl] added, and what is wrong with [decl].

    Naming the same thing twice is fine. A name that was not found is brought in
    as one that has been reported, so that its uses are not reported too. *)
