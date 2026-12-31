(** The filesystem, by {!Path}. A relative path is from the working directory.

    Any function here can raise [Sys_error] or [Unix.Unix_error] if the system
    refuses, except where it says otherwise. *)

val working_directory : unit -> Path.t

val in_directory : Path.t -> (unit -> 'a) -> 'a
(** [in_directory path f] runs [f] with [path] as the working directory, and
    then goes back to the one before, also if [f] raises. *)

val exists : Path.t -> bool
(** [exists path] is whether a file or directory is at [path]. A symbolic link
    counts only if what it leads to is there. *)

val canonicalize : Path.t -> Path.t
(** [canonicalize path] is the absolute path of what is at [path], without
    symbolic links or [..]. Two paths to one file give the same result. It
    raises if nothing is there. *)

val canonicalize_file : Path.t -> Path.t
(** [canonicalize_file path] is as [canonicalize], but the file at [path] does
    not have to be there: one that is open in an editor may not be saved yet.
    Its directory does have to be there. *)

val canonicalize_file_opt : Path.t -> Path.t option
(** [canonicalize_file_opt path] is [canonicalize_file path], or [None] if the
    system refuses, as when the directory is not there. *)

val is_executable : Path.t -> bool
(** [is_executable path] is whether [path] is a file that this process can run.
    A directory is not. It does not raise if nothing is there. *)

val read : Path.t -> string
(** [read path] is the whole of the file at [path], byte for byte. *)

val write_if_changed : Path.t -> string -> unit
(** [write_if_changed path text] is {!write}, but a file that has the [text]
    already keeps its time. So a build knows that nothing which is made from it
    changes. *)

val write : Path.t -> string -> unit
(** [write path text] makes a file at [path] that holds [text], or replaces what
    the one there holds. *)

val replace : Path.t -> string -> unit
(** [replace path text] makes the file at [path] hold [text], as {!write} does,
    but never leaves it with a part of [text]. If the disk is full, it raises
    and the file is as it was. For a file that a person wrote.

    It writes another file in the same directory and renames that, so the
    directory has to allow it. The file keeps its permissions, and a symbolic
    link still leads to it. A hard link does not: it keeps the old text. It
    raises if there is no file at [path], or one that cannot be written. *)

val remove : Path.t -> unit
(** [remove path] deletes the file at [path], which cannot be a directory. *)

val symlink : target:Path.t -> Path.t -> unit
(** [symlink ~target path] makes a symbolic link at [path] that leads to
    [target]. A relative [target] is taken from the directory of [path], as the
    link is followed. *)

val files_under : skip:(string -> bool) -> Path.t -> Path.t list
(** [files_under ~skip directory] is each file in [directory] and in the
    directories in it, at any depth, by name in each directory. A directory
    whose name [skip] is true for is left out with all that is in it. A link to
    a file counts, and a link to a directory is not followed, so that a circle
    of links ends. What cannot be read is left out: this does not raise. *)

val with_temporary_directory : prefix:string -> (Path.t -> 'a) -> 'a
(** [with_temporary_directory ~prefix f] is [f directory], where [directory] is
    a new and empty directory whose name starts with [prefix], by its canonical
    path. Afterwards it is removed with all that is in it, also if [f] raises. A
    symbolic link in it is removed, and not what it leads to. *)

val make_directory : Path.t -> unit
(** [make_directory path] makes the directory [path], and those above it that
    are missing. Nothing happens if it is there already. *)

(** When a file last changed, which is enough to see that it has. *)
module Stamp : sig
  type t
  (** The time of the last change, the size and the inode of a file. A file that
      is replaced by another, as an editor saves one, has a new inode. *)

  val of_file : Path.t -> t option
  (** [of_file path] is the stamp of the file at [path], or [None] if nothing is
      there. It follows a symbolic link. *)

  val equal : t -> t -> bool
end
