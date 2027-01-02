open Module_contents_intf.Types

(** What other phases look up. *)
module type Public = sig
  type t
  type module_
  type loaded

  type 'found looked_up = {
    found : ('found option, Source.Diagnostic.t) result;
        (** what the last name stands for. It is the error to report if there is
            nothing of that name, and [Ok None] when what is wrong has been
            reported, as where a module in the path was not found. *)
    last : Token.t option;
        (** the last name, if the lookup came to it: [None] if it stopped at a
            module before it *)
    modules : (Token.t * module_) list;
        (** each name before the last, with the module or functor that it stands
            for, the last first. It has those that were found before an error:
            `shape` in `shape::missing`, and `cell` in `cell::Cell`, where
            [cell] is a functor. *)
    first_found_in : t option;
        (** The module that has the first name among its names, if that name is
            a module, a functor or a module type: the file, for `shape` in
            `shape::sum`, the body of a functor or its parameters, for a name
            that they declare, and the module that a `using` takes the name
            from. Each other name of the path is found in the module before it.
            Where modules that are opened whole with `using module` have the
            name, and all of them for one thing, it is the first of those
            modules. It is [None] for a path of one name to an entity, where the
            first name was not found, and where the name is ambiguous, as two
            opened modules have it for two things. *)
  }
  (** What a path stands for, with the modules that it goes through:

      {v
      draw::shape::Point

      found      the type Point of shape
      last       the token `Point`
      modules    shape, the module in draw
                 draw, the module of the file
      v} *)

  val lookup : loaded:loaded -> Ast.path -> t -> entity looked_up
  (** [lookup ~loaded path m] is what [path] stands for at the top level of [m],
      with the names that the `using`s of its file bring in. The error for a
      name that is not there is:

      {v error: cannot find `hidden` in module `shape` v} *)

  val lookup_tag : loaded:loaded -> Ast.ty_tag -> t -> entity looked_up
  (** [lookup_tag ~loaded node m] is what `struct m::name` stands for, as
      [lookup] is for a path. The last name is looked for among the tags of the
      C header, and the keyword must be the one that the header has. *)
end

module type S = sig
  open Module_contents

  include
    Public
      with type t := t
       and type module_ := module_
       and type loaded := Loaded.t

  (** {1 The paths of modules}

      The path in a `using`, an alias or a module type sees only what is above
      it, so these take what the module has so far, and {!First_named} for the
      error.

      As above, the result is [Ok None] when what is wrong has been reported. *)

  val module_of_path :
    loaded:Loaded.t ->
    first_named:First_named.t ->
    Token.t list ->
    t ->
    module_ looked_up
  (** [module_of_path ~loaded ~first_named segments m] is the module or functor
      that the path [segments] stands for in [m], with the modules before it. *)

  val start : loaded:Loaded.t -> Token.t list -> t -> t place option
  (** [start ~loaded segments m] is the module that the first name of the path
      [segments] stands for in [m]. If a `using` brings that name in, it is the
      module that the path of the `using` starts at: `elem` for `order`, after
      `using module elem;`. *)

  val starts_at_parameter : loaded:Loaded.t -> Token.t list -> t -> bool
  (** [starts_at_parameter ~loaded segments m] is whether
      [start ~loaded segments m] is a parameter of a functor. *)

  val is_declared_there : loaded:Loaded.t -> Token.t list -> t -> bool
  (** [is_declared_there ~loaded segments m] is whether the last name of
      [segments] is a module that is declared by its module type in the module
      before it. For

      {v
      module type Holds {
          module order : Any;
          module type In { module o = order; }
      }
      module pair(e : Holds, b : e::In) { }
      v}

      it is so for `e::order`, and not for `b::o`, which `In` binds with `=`. *)

  val plain_module :
    Token.t ->
    (module_ option, Source.Diagnostic.t) result ->
    (t option, Source.Diagnostic.t) result
  (** [plain_module last found] is [found], or the error for a functor, where
      only a module can be. [last] is the last name of the path to it. *)

  val module_type_of_path :
    loaded:Loaded.t ->
    first_named:First_named.t ->
    Token.t list ->
    t ->
    t looked_up
  (** [module_type_of_path ~loaded ~first_named segments m] is the module type
      that the path [segments] stands for in [m], with the modules before it. *)

  (** {1 A name in one module} *)

  val explained :
    otherwise:Source.Diagnostic.t ->
    string ->
    Token.t ->
    t list ->
    Source.Diagnostic.t
  (** [explained ~otherwise name token modules] is what to say of [name],
      written at [token], when none of [modules] has it. It is [otherwise], or
      for a macro of a C header why that can't be used. *)
end
