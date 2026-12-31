(** What the queries of [Semantic] may read: the files that a client has open,
    the folders of its workspace, and the disk. It is the only module of
    [Semantic] that reads files.

    A client makes one for each question that it asks, or for a set of questions
    about one state of the files, as the language server does for a request. A
    workspace remembers each check that it made and what was found out from it,
    for as long as it lives. So two questions in one workspace check a file only
    once, and see the same files.

    {v
    open files, folders --> Workspace.make
                                 |
           Definition.at, References.in_file, Summary.at, ...
                                 |
                Workspace.analysis path   (checked once, then remembered)
                Workspace.module_files    (open text first, then the disk)
                Workspace.header_text     (a C header, for a place in it)
    v} *)

type open_file = { path : Path.t; text : string }
(** A file as a client has it, saved or not. *)

type t

val check :
  header_cache:C_headers.Cache.t ->
  open_files:open_file list ->
  Path.t ->
  (Driver.analysis, Driver.failure) result
(** [check ~header_cache ~open_files path] is what [Driver.analyse] finds in the
    [.clm] or [.clmi] at [path]. The files in [open_files] are read from there,
    and the others from disk. C headers that an earlier check read in the same
    order come from [header_cache].

    This does not raise when the compiler has a mistake in it: the exception is
    logged and becomes the failure, so that a client goes on with the other
    files. *)

val make :
  header_cache:C_headers.Cache.t ->
  folders:Path.t list ->
  analysed:(Path.t * (Driver.analysis, Driver.failure) result) list ->
  open_file list ->
  t
(** [make ~header_cache ~folders ~analysed open_files] is a workspace with the
    files in [open_files], and the modules on disk under [folders]. [analysed]
    has checks that the client made already of these files, by the path that
    each was checked at, so that they are not checked again. *)

val analysis : t -> Path.t -> (Driver.analysis, Driver.failure) result
(** [analysis t path] is the check of the file at [path], as {!check} makes it.
    It is made the first time that it is asked for, and then remembered. *)

val implementation : t -> Driver.file -> Driver.analysis option
(** [implementation t interface] is the check of the [.clm] beside [interface],
    which is a [.clmi], as {!analysis} makes it. It is [None] if there is no
    such file, or its check failed. *)

val module_files : t -> open_file list
(** [module_files t] is each [.clm] and [.clmi] that is open in [t] or is under
    its folders, once, in the order of their canonical paths. An open file has
    the text and the path that the client gave, and one on disk its text there
    and its canonical path. A directory whose name starts with `.` or `_` is
    left out, as `.git` and the `_build` of dune, which has a copy of each file.
*)

val header_text : t -> Path.t -> string option
(** [header_text t path] is the text of the C header at [path], read from disk
    once. It is [None] if the header has gone since a check read it. *)

val canonical : t -> Path.t -> Path.t
(** [canonical t path] is [path] without symbolic links, if the file is there,
    so that two paths to one file are equal. *)

val index : t -> Driver.analysis -> Check_index.t
(** [index t analysis] is what the files of [analysis] declare, found once in
    [t] for each file that a check started from. *)
