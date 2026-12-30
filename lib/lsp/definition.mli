(** Going from a name to where it is declared or defined.

    For `shape::sum(p)` in `main.clm`, with a `shape.clmi` and a `shape.clm`:

    {v
                      +-- Declaration --> shape.clmi:   int sum(Point* p);
      shape::sum -----+
                      +-- Definition ---> shape.clm:    int sum(Point* p) {
    v}

    To check `main.clm` only the `.clmi` is read. So the `.clm` is read and
    checked when a definition in it is asked for. *)

type goal =
  | Declaration
      (** in the [.clmi] of a module that has one, and in the module type of a
          module that is given one *)
  | Definition
      (** in the [.clm] if it is there. What the [.clm] does not have, such as a
          type with a body in the [.clmi], is defined in the [.clmi]. What a
          module type gives a module is defined in the code behind it:
          `s::compare` in `int_ord` for `module s : Ord = int_ord;`, and in the
          braces for [module s : Ord { ... }]. *)

val at :
  goal ->
  Document.t ->
  Linol.Lsp.Types.Position.t ->
  Linol.Lsp.Types.Location.t list
(** [at goal doc position] is where the name at [position] is declared or
    defined, and empty if there is no name.

    - The name of a module goes to the start of its file.
    - A module type goes to where it is written, also from another name for it.
    - What a C header declares goes to the header. A definition is the one that
      the headers have, or else the declaration.
    - A module of C headers goes to each header, which is why this is a list. *)
