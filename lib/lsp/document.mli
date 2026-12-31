(** A file that is open in the editor, with all that a check found out about it.

    What the editor has open is newer than what is on disk. So what the file
    includes is read from the other open files, or else from disk. *)

type open_file = { uri : Linol.Lsp.Types.DocumentUri.t; text : string }
(** A file as the editor has it, saved or not. *)

type t = {
  uri : Linol.Lsp.Types.DocumentUri.t;
  positions : Text_pos.t;
      (** converts the places in its text to those of the editor *)
  analysis : (Driver.analysis, Driver.failure) result;
  open_files : open_file list;  (** when it was checked *)
  header_cache : C_headers.Cache.t;
      (** of the server, for the files that are checked for this one later *)
}

val analyse :
  Text_pos.encoding ->
  header_cache:C_headers.Cache.t ->
  open_files:open_file list ->
  open_file ->
  t
(** [analyse encoding ~header_cache ~open_files file] checks [file]. The editor
    counts the characters of a line by [encoding]. C headers that an earlier
    check read in the same order come from [header_cache].

    This does not raise when the compiler has a mistake in it: the exception is
    logged and becomes the failure of this file, so that the server goes on. *)

val implementation : t -> Driver.file -> Driver.analysis option
(** [implementation doc interface] is what a check finds in the [.clm] beside
    [interface], which is a [.clmi] that the file of [doc] includes. It is read
    and checked when this is called, and [None] if there is none. *)

val uri_of : t -> Path.t -> Linol.Lsp.Types.DocumentUri.t
(** [uri_of doc path] is the URI to send for the file at [path]. For an open
    file that is the one the editor gave, even if [path] reaches it in another
    way, as through a symbolic link. For any other it is made from the canonical
    path. *)
