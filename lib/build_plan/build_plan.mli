(** The ninja file that builds a program. *)

type options = {
  include_paths : string list;
  defines : string list;
  library_paths : string list;
  libraries : string list;
}
(** As the C compiler has them. *)

type t = {
  compiler : string;  (** the path of `clamc` *)
  build_dir : string;
  options : options;
  root : Driver.scanned;
  others : Driver.scanned list;
  output : string;  (** the executable *)
}

val ninja : t -> string
(** The text of the file. The paths in it are from the directory that ninja is
    run in. *)
