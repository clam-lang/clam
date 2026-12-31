(** Answers a hover request with {!Semantic.Summary.at}: what the name under the
    mouse stands for, as a block of Clam in Markdown. *)

val at :
  Semantic.Workspace.t ->
  Document.t ->
  Linol.Lsp.Types.Position.t ->
  Linol.Lsp.Types.Hover.t option
(** [at workspace doc position] is the summary of the name at [position] in the
    file of [doc], over the range of the name. It is [None] where
    {!Semantic.Summary.at} is. *)
