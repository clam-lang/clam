(** Where a file first gives each name that a module, or a module type, can
    have.

    The path in a `using`, an alias or a module type sees only what is above it.
    With this, {!Path_lookup} can say that a name comes further down, and not
    only that it is not there:

    {v
    module v = vec;                 error: `vec` is used before it is declared
    module vec = #include "vec";
    v}

    For these two lines, [for_modules] has where `v` and `vec` are declared.

    A module type and a functor have names of their own, and those of the file
    [around] them:

    {v
    module lib = #include "lib";      the file: lib, pick, inner
    module pick(elem : Ord) {           the parameters: none
        using module lib;                 the body: y
        module y = inner;
    }
    module inner = #include "other";
    v}

    The body does not give the name `inner`. If `lib` has an `inner`, that is
    what `y` is, and the one of the file is not looked at. *)

type t = {
  for_modules : Source.Span.t String.Map.t;
  for_module_types : Source.Span.t String.Map.t;
  around : t option;
      (** those of what this is written in, as [around] of a [Modules.t] *)
}

val empty : t
(** No names, as for the parameters of a functor, which are found by what has
    been read of them. *)

val of_declarations : Ast.decl list -> t
(** [of_declarations decls] has the names that [decls] give, without those
    inside a module type or a functor. A name in a `using` is in both maps, as
    it can be for either. *)

val within : around:t -> t -> t
(** [within ~around t] is what the declarations of a module type or a functor
    see: the names that it gives, [t], and [around] them those of what it is
    written in. *)
