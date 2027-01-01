(** Going from a name to where it is declared or defined.

    For `shape::sum(p)` in `main.clm`, with a `shape.clmi` and a `shape.clm`:

    {v
                      +-- Declaration --> shape.clmi:   int sum(Point* p);
      shape::sum -----+
                      +-- Definition ---> shape.clm:    int sum(Point* p) {
    v}

    To check `main.clm` only the `.clmi` is read. So the `.clm` is read and
    checked when a definition in it is asked for ({!Workspace.implementation}).
*)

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

type written_in =
  | Clam of Driver.file
  | C_header  (** read again from the disk ({!Workspace.header_text}) *)

type target = {
  path : Path.t;
  text : string;  (** of the file at [path] *)
  span : Source.Span.t;
      (** the name. In a C header it is only where the name starts. *)
  written_in : written_in;
}
(** A place that a search found. *)

val at : goal -> Workspace.t -> Path.t -> Source.Offset.t -> target list
(** [at goal workspace path offset] is where the name at [offset] in the file at
    [path] is declared or defined. It is empty if there is no name there, or the
    file could not be checked.

    - The name of a module goes to the start of its file.
    - A module type goes to where it is written, also from another name for it.
    - What a C header declares goes to the header. A definition is the one that
      the headers have, or else the declaration.
    - A module of C headers goes to each header, which is why this is a list. *)

val of_referent :
  goal -> Workspace.t -> Driver.analysis -> Named.referent -> target list
(** [of_referent goal workspace analysis referent] is where [referent], which a
    name in the root of [analysis] stands for, is declared or defined, as for
    {!at}. Each step of the search is a lookup in what [workspace] has found
    (see {!Check_index}), so many searches in one workspace cost as much as
    their steps. *)
