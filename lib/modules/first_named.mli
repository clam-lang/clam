(** Where a file first gives each name that a module, or a module type, can
    have.

    The path in a `using`, an alias or a module type sees only what is above it.
    With this, {!Path_lookup} can say that a name comes further down, and not
    only that it is not there:

    {v
    module v = vec;                 error: `vec` is used before it is declared
    module vec = #include "vec";
    v}

    For these two lines, [for_modules] has where `v` and `vec` are declared. *)

type t = {
  for_modules : Source.Span.t String.Map.t;
  for_module_types : Source.Span.t String.Map.t;
}

val of_declarations : Ast.decl list -> t
(** [of_declarations decls] has the names that [decls] give, without those
    inside a module type or a functor. A name in a `using` is in both maps, as
    it can be for either. *)

val hide : inner:t -> outer:t -> t
(** [hide ~inner ~outer] is what the declarations of a module type or a functor
    see: a name of [inner] hides the one of [outer], which is around it. *)
