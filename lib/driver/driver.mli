(** Reads files, runs the phases over them and runs the C compiler. *)

type source = {
  path : string;  (** as it was reached, for people *)
  text : string;
  diagnostics : Source.Diagnostic.t list;
}

type 'a outcome = {
  sources : source list;
      (** every file read, a module's own files after those it includes *)
  output : 'a option;  (** [None] when a source has an error *)
}

type options = {
  include_paths : string list;  (** `-I`: where C headers are looked for *)
  defines : string list;  (** `-D`: macros defined before every C header *)
  library_paths : string list;  (** `-L` *)
  libraries : string list;  (** `-l` *)
}
(** As the C compiler has them. *)

type failure = string
(** What went wrong outside the language: a file that cannot be read, or a
    failure of the C compiler. *)

val resolve : options -> string -> (unit outcome, failure) result
(** Resolve the names of the module in a [.c6] file, against the interfaces of
    the modules it includes. *)

val check : options -> string -> (unit outcome, failure) result
(** The same, and type check it. *)

val build : options -> string -> output:string -> (unit outcome, failure) result
(** Check a file and every module it includes, each on its own, and link them
    into an executable. The file is the program's root: it has the `main` that
    the program starts at. *)

val run : options -> string -> (int outcome, failure) result
(** Build a file as [build] does, run it and give its exit status, which is 128
    and the signal's number when a signal stops it. *)
