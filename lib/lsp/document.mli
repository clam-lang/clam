(** An open file, checked. What it includes is read from the other open files,
    or else from disk. *)

type t = {
  uri : Linol.Lsp.Types.DocumentUri.t;
  positions : Text_pos.t;
  analysis : (Driver.analysis, Driver.failure) result;
  open_files : (Path.t * string) list;  (** when it was checked *)
}

val analyse :
  Text_pos.encoding ->
  open_files:(Path.t * string) list ->
  Linol.Lsp.Types.DocumentUri.t ->
  string ->
  t

val implementation : t -> Driver.file -> Driver.file option
(** The [.clm] of a [.clmi] that the file includes, read when this is called.
    [None] if there is none. *)
