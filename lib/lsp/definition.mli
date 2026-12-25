val at :
  Document.t -> Linol.Lsp.Types.Position.t -> Linol.Lsp.Types.Location.t option
(** Where the name at a position is declared. A name of another module goes to
    its [.clmi] if it has one, and a module's name to its file. [None] for what
    a C header declares. *)
