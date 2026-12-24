(** Reads files, runs the phases over them. *)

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

type failure = string
(** What went wrong outside the language: a file that cannot be read. *)

val resolve : string -> (unit outcome, failure) result
(** Resolve the names of the module in a [.c6] file, against the interfaces of
    the modules it includes. *)

val check : string -> (unit outcome, failure) result
(** The same, and type check it. *)
