(** What the queries of [Semantic] may read: the files that a client has open,
    the folders of its workspace, and the disk. It is the only module of
    [Semantic] that reads files.

    A client makes one for each question that it asks, or for a set of questions
    about one state of the files, as the language server does for a request. A
    workspace remembers each check that it made and what was found out from it,
    for as long as it lives. So two questions in one workspace check a file only
    once, and see the same files: the folders are read once too, the first time
    that a query lists them.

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
  header_directories:C_compiler.header_directories ->
  header_cache:C_headers.Cache.t ->
  interface_store:Interface_artifact.Store.t ->
  open_files:open_file list ->
  Path.t ->
  (Driver.analysis, Driver.failure) result
(** [check ~header_directories ~header_cache ~interface_store ~open_files path]
    is what [Driver.analyse] finds in the [.clm] or [.clmi] at [path]. The files
    in [open_files] are read from there, and the others from disk. A C header
    such as `<stdio.h>` is looked for in [header_directories]. C headers that an
    earlier check read in the same order come from [header_cache], and each
    interface that it includes from [interface_store] if neither it nor what it
    includes has changed.

    It is for a client that checks a file outside of any workspace, as the
    language server does in [Document.analyse] for the diagnostics of an open
    file. A workspace checks its files with it.

    This does not raise when the compiler has a mistake in it: the exception is
    logged and becomes the failure, so that a client goes on with the other
    files. *)

val make :
  header_directories:C_compiler.header_directories ->
  header_cache:C_headers.Cache.t ->
  interface_store:Interface_artifact.Store.t ->
  folders:Path.t list ->
  analysed:(Path.t * (Driver.analysis, Driver.failure) result) list ->
  open_file list ->
  t
(** [make ~header_directories ~header_cache ~interface_store ~folders ~analysed
     open_files] is a workspace with the files in [open_files], and the modules
    on disk under [folders]. Its checks use [header_directories], [header_cache]
    and [interface_store] as {!check} does. [analysed] has checks that the
    client made already of these files, by the path that each was checked at, so
    that they are not checked again.

    A file is known by its canonical path ({!canonical}), so a file that is
    reached by two paths, as through a symbolic link, is checked once. *)

val analysis : t -> Path.t -> (Driver.analysis, Driver.failure) result
(** [analysis t path] is the check of the file at [path], as {!check} makes it.
    It is made the first time that it is asked for, by any path to the file, and
    then remembered. *)

val check_edited :
  t ->
  open_file list ->
  Path.t list ->
  (Driver.analysis, Driver.failure) result list
(** [check_edited t edited paths] is the check of each file of [paths], in their
    order, as it would be if each file of [edited] had the text that it has
    there, as after a rename. The other files are read as {!analysis} reads
    them. [t] does not remember these checks, and {!analysis} gives the same as
    before. *)

val module_files : t -> open_file list
(** [module_files t] is each [.clm] and [.clmi] that is open in [t] or is under
    its folders, once, in the order of their canonical paths. An open file has
    the text and the path that the client gave, and one on disk its text there
    and its canonical path. A directory whose name starts with `.` or `_` is
    left out, as `.git` and the `_build` of dune, which has a copy of each file.
    The folders are read the first time that this is asked for, and a change on
    disk after that is not seen in [t]. *)

(** {1 Modules and the files that include them}

    A module is known by the canonical path of its files without the extension:
    [/src/shape] for `shape.clmi` and `shape.clm` in [/src]. *)

val module_of : t -> Path.t -> Path.t
(** [module_of t path] is the module of the file at [path]. *)

val files_of_module : t -> Path.t -> open_file list
(** [files_of_module t module_] is the [.clmi] and the [.clm] of [module_] that
    {!module_files} has, in the order of their paths. It is empty for a module
    that is in none of the folders and open in no editor. *)

val including : t -> Path.t -> open_file list
(** [including t module_] is each of {!module_files} that has an `#include` of
    [module_] itself, as [module shape = #include "shape";] in `main.clm` for
    [/src/shape], in the order of their paths. Those that include a file that
    includes [module_] are not there. The first time that this is asked for,
    each file of {!module_files} is parsed, once. *)

(** {1 For the queries of [Semantic]}

    A client does not need these: they are how the queries read the workspace,
    and what they find out once. *)

val implementation : t -> Driver.file -> Driver.analysis option
(** [implementation t interface] is the check of the [.clm] beside [interface],
    which is a [.clmi], as {!analysis} makes it. It is [None] if there is no
    such file, or its check failed. *)

val header_text : t -> Path.t -> string option
(** [header_text t path] is the text of the C header at [path], read from disk
    once. It is [None] if the header has gone since a check read it. *)

val is_system_header : t -> Path.t -> bool
(** [is_system_header t path] is whether the C header at [path] is in one of the
    directories where the C compiler looks by itself, as `<stdio.h>` is. The
    header of a library that is installed there is one too. *)

val canonical : t -> Path.t -> Path.t
(** [canonical t path] is [path] without symbolic links, if the file is there,
    so that two paths to one file are equal. *)

val index : t -> Driver.analysis -> Check_index.t
(** [index t analysis] is what the files of [analysis] declare, found once in
    [t] for each file that a check started from. *)
