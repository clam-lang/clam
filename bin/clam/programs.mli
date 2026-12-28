(** Finds and starts the other programs that `clam` needs: `clamc`, `ninja`,
    `git` and the program that it has built. *)

val find : string -> Path.t option
(** [find name] is the path of the program called [name], in the first directory
    of the `PATH` that has one. *)

val start :
  Path.t ->
  string list ->
  stdin:Unix.file_descr ->
  stdout:Unix.file_descr ->
  stderr:Unix.file_descr ->
  int
(** [start program args ~stdin ~stdout ~stderr] starts the program at the path
    [program] and does not wait for it. [args] are its arguments, without its
    name. The result is its process id. *)
