val at :
  Document.t -> Linol.Lsp.Types.Position.t -> Linol.Lsp.Types.Location.t list
(** Where the name at a position is declared. A name of another module goes to
    its [.clmi] if it has one, and a module's name to its file. What a C header
    declares goes to the header, and a module of C headers to each of them. *)
