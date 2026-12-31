(** Answers a request for the declaration or the definition of the name at a
    place, with {!Semantic.Definition.at}. *)

val at :
  Semantic.Definition.goal ->
  Semantic.Workspace.t ->
  Document.t ->
  Linol.Lsp.Types.Position.t ->
  Linol.Lsp.Types.Location.t list
(** [at goal workspace doc position] is each place where the name at [position]
    in the file of [doc] is declared or defined. A place in an open file has the
    URI that the editor gave it ({!Document.uri_of}). *)
