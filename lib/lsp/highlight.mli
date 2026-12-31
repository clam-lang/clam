(** Answers a request for the names to mark in a file when the cursor is on one,
    with {!Semantic.References.in_file}. *)

val at :
  Semantic.Workspace.t ->
  Document.t ->
  Linol.Lsp.Types.Position.t ->
  Linol.Lsp.Types.DocumentHighlight.t list
(** [at workspace doc position] is each name in the file of [doc] that is the
    same thing as the name at [position]. None has a kind, as which ones are
    read and which are written is not known. *)
