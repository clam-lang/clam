(** A file that is open in the editor, with all that a check found out about it.

    What the editor has open is newer than what is on disk. So what the file
    includes is read from the other open files, or else from disk. *)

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
  client_files : Client_files.t;
      (** when it was checked, and those of now in a request about it *)
  header_directories : C_compiler.header_directories;
      (** of the server, as the next two are *)
  header_cache : C_headers.Cache.t;
      (** of the server, for the files that are checked for this one later *)
  interface_store : Interface_artifact.Store.t;  (** of the server, too *)
}

val analyse :
  Text_pos.encoding ->
  header_directories:C_compiler.header_directories ->
  header_cache:C_headers.Cache.t ->
  interface_store:Interface_artifact.Store.t ->
  client_files:Client_files.t ->
  Client_files.open_file ->
  t
(** [analyse encoding ~header_directories ~header_cache ~interface_store
     ~client_files file] checks [file], with the other open files in
    [client_files]. The editor counts the characters of a line by [encoding]. A
    C header such as `<stdio.h>` is looked for in [header_directories]. C
    headers that an earlier check read in the same order come from
    [header_cache], and the interfaces that it includes from [interface_store]
    if they have not changed.

    This does not raise when the compiler has a mistake in it: the exception is
    logged and becomes the failure of this file, as {!Semantic.Workspace.check}
    says. *)

val read_from_editor : Linol.Lsp.Types.DocumentUri.t -> bool
(** [read_from_editor uri] is whether a check reads the file at [uri] from the
    editor when it is open there, as it does a [.clm] or a [.clmi]. A C header
    is always read from disk. *)

val path : t -> Path.t
(** [path doc] is the path that the file of [doc] was checked at, which the
    queries of [Semantic] take. *)

val workspace : t -> Semantic.Workspace.t
(** [workspace doc] is what the queries of a request about [doc] read: the open
    files and the modules under the folders in [doc.client_files], and the check
    of [doc], which is not made again. The server answers a request with what
    the editor has then in [doc.client_files], so a file that a query checks has
    the newest text of the editor, while the check of [doc] is only up to date
    with the files that it read. *)

val uri_of : t -> Path.t -> Linol.Lsp.Types.DocumentUri.t
(** [uri_of doc path] is the URI to send for the file at [path], as
    {!Client_files.uri_of} finds it in [doc.client_files]. Each place in an
    answer gets its URI here. *)
