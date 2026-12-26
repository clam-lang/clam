(** The ninja file that builds a program. *)

type options = {
  include_paths : Path.t list;
  defines : string list;
  verify : bool;  (** whether `clamc` gets `-fverify-intermediate-code` *)
  library_paths : Path.t list;
  libraries : string list;
}
(** The others are as the C compiler has them. *)

type t = {
  compiler : Path.t;  (** the path of `clamc` *)
  build_dir : Path.t;
  options : options;
  root : Driver.scanned;
  others : Driver.scanned list;
  output : Path.t;  (** the executable *)
}

val checked : t -> Path.t
(** The target that compiles every module to C and goes no further. The default
    one makes the executable. *)

val warnings : t -> Path.t list
(** For each module, the file with its warnings, the root's first. A module with
    an error has none. *)

val ninja : t -> (string, Ninja.error) result
(** The text of the file. The paths in it are from the directory that ninja is
    run in. *)
