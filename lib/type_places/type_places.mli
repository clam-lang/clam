(** Finds where a file says what a type is. A {!Modules.t} has the symbols of
    the types and not their places, so the syntax is searched for them. That is
    done only for an error that has no other place.

    {v
    // lib.clmi
    module s : { type Q; };

    // lib.clm
    module two = #include "two";
    type Row = two::Two*;           Row     Written, at `two::Two*`
    module s = two;                 s::Q    By_module, at `two`
    v} *)

type t =
  | Written of Source.Span.t  (** the type on the right of `type T = ...;` *)
  | By_module of Source.Span.t
      (** what is given to a module with a module type, which has the type *)

val in_file : Ast.decl list -> Modules.t -> t Symbol.Map.t
(** [in_file decls m] is the place of each type that the file with [decls]
    defines, where [m] has the names of the file. Those in the modules and the
    functors that are written there are included. A type of a functor that the
    `.clmi` declares has the place of the one in the body here. Those of a
    module that a functor makes are not included, as the functor says what they
    are. *)
