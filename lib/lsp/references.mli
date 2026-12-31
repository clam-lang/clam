(** Answers a request for the references to the name at a place, with
    {!Semantic.References.in_workspace}. *)

val at :
  include_declaration:bool ->
  Semantic.Workspace.t ->
  Document.t ->
  Linol.Lsp.Types.Position.t ->
  Linol.Lsp.Types.Location.t list
(** [at ~include_declaration workspace doc position] is each name in the files
    of [workspace] that is the same thing as the name at [position] in the file
    of [doc]. A name in an open file has the URI that the editor gave it
    ({!Document.uri_of}). *)
