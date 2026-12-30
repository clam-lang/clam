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

val bring_in :
  taken:taken ->
  first_named:First_named.t ->
  Ast.using_decl ->
  Module_contents.t ->
  Module_contents.used * Source.Diagnostic.t list
(** [bring_in ~taken ~first_named decl m] is what the `using`s of [m] bring in,
    with [decl] added, and what is wrong with [decl].

    Naming the same thing twice is fine. A name that was not found is brought in
    as one that has been reported, so that its uses are not reported too. *)
