type goal =
  | Declaration  (** in the [.clmi] of a module that has one *)
  | Definition  (** in the [.clm] if it is there, and otherwise as above *)

val at :
  goal ->
  Document.t ->
  Linol.Lsp.Types.Position.t ->
  Linol.Lsp.Types.Location.t list
(** Where the name at a position is declared or defined. A module's name goes to
    its file. What a C header declares goes to the header, and a module of C
    headers to each of them. *)
