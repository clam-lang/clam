(** The filesystem, by {!Path}. A relative path is from the working directory. A
    failure raises [Sys_error] or [Unix.Unix_error]. *)

val working_directory : unit -> Path.t

val in_directory : Path.t -> (unit -> 'a) -> 'a
(** Run a function with another working directory. *)

val exists : Path.t -> bool
(** Whether something is there, through symlinks. *)

val canonicalize : Path.t -> Path.t
(** The absolute path without symlinks or [..]. Something has to be there. *)

val canonicalize_file : Path.t -> Path.t
(** The same for a file that may not be there, as one that is open in an editor
    may not be saved yet. Its directory has to be. *)

val canonicalize_file_opt : Path.t -> Path.t option
(** {!canonicalize_file}, or [None] if it fails. *)

val is_executable : Path.t -> bool
(** Whether it is a file that this process can run. *)

val read : Path.t -> string

val write : Path.t -> string -> unit
(** Make the file, or replace what it holds. *)

val remove : Path.t -> unit
(** Of a file. *)

val make_directory : Path.t -> unit
(** With those above it. Nothing happens if it is there already. *)
