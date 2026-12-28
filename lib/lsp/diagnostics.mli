(** The errors and warnings of a file, as an editor takes them. *)

val of_document : Document.t -> Linol.Lsp.Types.Diagnostic.t list
(** [of_document doc] is the diagnostics of the file of [doc] itself, and not of
    those that it includes. An editor shows one text for each, so the message,
    the label and the notes are put together, each on a line of its own.

    If the file could not be checked at all, there is one at its start that says
    why. *)
