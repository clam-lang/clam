(** The order in which a sweep of checks goes through the open files.

    A request about a file waits until that file is checked. While the user
    types in a large file, each sweep is overtaken during the check of that
    file, so a file after it would never be checked. A file that a request waits
    for therefore comes first:

    {v
    open        main.clm, other.clm, shape.clm
    edited      main.clm
    hover on    other.clm
    order       other.clm, main.clm, shape.clm
    v} *)

module Uri := Linol.Lsp.Types.DocumentUri

val sort :
  waited_for:(Uri.t -> bool) ->
  last_edited:Uri.t option ->
  Uri.t list ->
  Uri.t list
(** [sort ~waited_for ~last_edited uris] puts first the files that a request
    waits for, then the one that was edited last, as the user looks at it, and
    then the others. Each group is in the order of the URIs. *)
