(** A file that is open in the editor, with all that a check found out about it.

    What the editor has open is newer than what is on disk. So what the file
    includes is read from the other open files, or else from disk. *)

type open_file = { uri : Linol.Lsp.Types.DocumentUri.t; text : string }
(** A file as the editor has it, saved or not. *)

(** The files that a check read: its own, the [.clmi] and [.clm] files of the
    modules that it includes, and the C headers. *)
type files_read =
  | Only of Path.Set.t  (** by their canonical paths *)
  | Any  (** of a check that failed, as what it read is not known *)

type t = {
  uri : Linol.Lsp.Types.DocumentUri.t;
  positions : Text_pos.t;
      (** converts the places in its text to those of the editor *)
  analysis : (Driver.analysis, Driver.failure) result;
  files_read : files_read;
      (** a change to one of them can change [analysis], and no other can *)
  open_files : open_file list;
      (** when it was checked, and those open now in a request about it *)
  header_cache : C_headers.Cache.t;
      (** of the server, for the files that are checked for this one later *)
  interface_store : Interface_artifact.Store.t;  (** of the server, too *)
}

val analyse :
  Text_pos.encoding ->
  header_cache:C_headers.Cache.t ->
  interface_store:Interface_artifact.Store.t ->
  open_files:open_file list ->
  open_file ->
  t
(** [analyse encoding ~header_cache ~interface_store ~open_files file] checks
    [file]. The editor counts the characters of a line by [encoding]. C headers
    that an earlier check read in the same order come from [header_cache], and
    the interfaces that it includes from [interface_store] if they have not
    changed.

    This does not raise when the compiler has a mistake in it: the exception is
    logged and becomes the failure of this file, as {!Semantic.Workspace.check}
    says. *)

val path_of_uri : Linol.Lsp.Types.DocumentUri.t -> Path.t
(** [path_of_uri uri] is the path of the file at [uri], as the editor has it,
    with its links. *)

val canonical_path : Linol.Lsp.Types.DocumentUri.t -> Path.t
(** [canonical_path uri] is the path of the file at [uri], without symbolic
    links if the file exists, as in {!files_read}. *)

val read_from_editor : Linol.Lsp.Types.DocumentUri.t -> bool
(** [read_from_editor uri] is whether a check reads the file at [uri] from the
    editor when it is open there, as it does a [.clm] or a [.clmi]. A C header
    is always read from disk. *)

val path : t -> Path.t
(** [path doc] is the path that the file of [doc] was checked at, which the
    queries of [Semantic] take. *)

val workspace : folders:Path.t list -> t -> Semantic.Workspace.t
(** [workspace ~folders doc] is what the queries of a request about [doc] read:
    the files in [doc.open_files], the modules under [folders], and the check of
    [doc], which is not made again. The server answers a request with the files
    that are open then in [doc.open_files], so a file that a query checks has
    the newest text of the editor, while the check of [doc] is only up to date
    with the files that it read. *)

val uri_of : t -> Path.t -> Linol.Lsp.Types.DocumentUri.t
(** [uri_of doc path] is the URI to send for the file at [path]. For an open
    file that is the one the editor gave, even if [path] reaches it in another
    way, as through a symbolic link. For any other it is made from the canonical
    path. *)
