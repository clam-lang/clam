(** Runs the other programs that Clam needs, such as `ninja`, `clang` and `git`,
    and waits for each to end.

    No function here uses a shell, so an argument is given to the program as it
    is. Each one raises [Unix.Unix_error] if the program cannot be started. *)

(** Which program to run. *)
type program =
  | At of Path.t
      (** The file at a path. A path with no slash is a file in the working
          directory, and is not looked for on the `PATH`. *)
  | On_path of string  (** The first with this name on the `PATH`. *)

val find_on_path : string -> Path.t option
(** [find_on_path name] is the path of the program called [name], in the first
    directory of the `PATH` that has one. *)

(** How a program ended. *)
type outcome =
  | Exited of int  (** By itself, with this status: 0 if it succeeded. *)
  | Killed_by of Sys.signal  (** As by `abort()` or Ctrl-C. *)

val run : program -> string list -> outcome
(** [run program args] runs [program] with the arguments [args], its own name
    not among them. It shares the standard input, output and errors of this
    process, so it can read from the terminal. *)

(** Whether what a program writes to its standard error is shown. *)
type errors = Shown | Hidden

val run_quietly : program -> string list -> errors:errors -> outcome
(** [run_quietly program args ~errors] runs [program] with an empty input, and
    does not show its output. *)

val fold_lines :
  program -> string list -> init:'a -> f:('a -> string -> 'a) -> 'a * outcome
(** [fold_lines program args ~init ~f] runs [program] and calls [f] with each
    line that it writes, as soon as the line is there. Its output and its errors
    are read together, in the order that they were written in. [f] gets the
    result of the call before it, and [init] the first time. The line comes
    without its line break. *)

val read_errors :
  program -> string list -> set:(string * string) list -> string * outcome
(** [read_errors program args ~set] runs [program] with an empty input, and is
    all that it writes to its standard error. Its output is not shown. Each
    [(name, value)] in [set] is a variable of its environment, in place of the
    one that this process has. *)
