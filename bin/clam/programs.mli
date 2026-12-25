(** The other programs that this one runs. *)

val find : string -> Path.t option
(** The path of a program on the `PATH`. *)

val start :
  Path.t ->
  string list ->
  stdin:Unix.file_descr ->
  stdout:Unix.file_descr ->
  stderr:Unix.file_descr ->
  int
(** Start the program at a path, with its arguments after its name. The result
    is its process id. *)
