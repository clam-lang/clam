(** Reads files and runs the phases over them. *)

type source = {
  path : string;  (** as it was reached, for people *)
  text : string;
  diagnostics : Source.Diagnostic.t list;
}

val resolve : string -> (source list, string) result
(** Resolve the names of the module in a [.c6] file, against the interfaces of
    the modules it includes. Gives every file read, a module's own files after
    those it includes. [Error] when the file itself cannot be read. *)
