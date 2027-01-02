(** Finds where a file says what a type or a module is. A {!Modules.t} has the
    symbols of the types and not their places, and [Mono] knows of a module only
    its path. So the syntax is searched for them. That is done only for an error
    that has no other place.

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

val in_file :
  loaded:Modules.Loaded.t -> Ast.decl list -> Modules.t -> t Symbol.Map.t
(** [in_file ~loaded decls m] is the place of each type that the file with
    [decls] defines, where [m] has the names of the file and [loaded] the files
    that it reaches. Those in the modules and the functors that are written
    there are included. A type of a functor that the `.clmi` declares has the
    place of the one in the body here. Those of a module that a functor makes
    are not included, as the functor says what they are. *)

val of_module_in_file :
  loaded:Modules.Loaded.t ->
  Ast.decl list ->
  Modules.t ->
  path:string list ->
  Source.Span.t option
(** [of_module_in_file ~loaded decls m ~path] is where the file with [decls]
    defines a module that its `.clmi` declares by a module type, or one inside
    it. It is the `two` of `module s = two;` above for [[ "s" ]].

    For a module inside, it goes as far into the braces of this file as it can:

    {v
    module outer {
        module inner = b::t;       ["s"; "inner"]     at `b::t`
    }
    module s = outer;              ["s"]              at `outer`
    v}

    With `module s = b::u;` it is `b::u` for both, as the `inner` of `b::u` is
    in another file. It is [None] if the `.clmi` declares no module of that
    name, or the file does not define it. *)

type inside_braces = {
  at : Source.Span.t;
  path : string list;  (** the rest of the path, from what is at [at] *)
}

val in_braces :
  Ast.decl list -> at:Source.Span.t -> path:string list -> inside_braces
(** [in_braces decls ~at ~path] is where the file with [decls] defines the
    module [path] of the module or the functor whose name is at [at], if that is
    written in braces:

    {v
    module outer {
        module inner = h;       ["inner"], from `outer`:    `h`, and []
    }
    v}

    It goes only as far as these braces do. With `module inner = b::u;` and
    [["inner"; "t"]], it is `b::u` and [["t"]]. It is [at] and [path] themselves
    if there are no braces, as for the `b::u` of `module s = b::u;`. *)
