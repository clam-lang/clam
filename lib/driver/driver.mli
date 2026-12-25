(** Reads files, and runs the phases over them. *)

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
}
(** As the C compiler has them. *)

type failure = string
(** What went wrong outside the language: a file that cannot be read. *)

val resolve : options -> string -> (unit outcome, failure) result
(** Resolve the names of the module in a [.c6] file, against the interfaces of
    the modules it includes. *)

val check : options -> string -> (unit outcome, failure) result
(** The same, and type check it. *)

(** Whether a module is the one with the `main` that a program starts at. *)
type role = Module | Root

type compiled = {
  c : string;
  files : string list;  (** every file that was read, C headers too *)
}

val compile : options -> role -> string -> (compiled outcome, failure) result
(** Check a module and compile it to C, against the interfaces of the modules it
    includes. That of a [Root] ends with C's `main`. *)

val runtime : string
(** The C that every program needs once, whatever its modules. *)

type scanned = {
  implementation : string;
  interfaces : string list;
      (** the files that compiling it reads for the module's own interface and
          for each module it includes itself *)
}

val scan : string -> (scanned list, failure) result
(** The modules of the program whose root is a [.c6] file, the root first. The
    files are only parsed. A module that cannot be found is left out, as
    compiling the one that includes it reports it. *)
