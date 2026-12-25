(** An open file, checked. What it includes is read from the other open files,
    or else from disk. *)

type t = {
  uri : Linol.Lsp.Types.DocumentUri.t;
  positions : Text_pos.t;
  analysis : (Driver.analysis, Driver.failure) result;
}

val analyse :
  Text_pos.encoding ->
  open_files:(Path.t * string) list ->
  Linol.Lsp.Types.DocumentUri.t ->
  string ->
  t
