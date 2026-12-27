(** Reads files, and runs the phases over them. *)

type source = {
  path : Path.t;  (** as it was reached, for people *)
  text : string;
  diagnostics : Source.Diagnostic.t list;
}

type 'a outcome = {
  sources : source list;
      (** every file read, a module's own files after those it includes *)
  output : 'a option;  (** [None] when a source has an error *)
}

type options = {
  include_paths : Path.t list;  (** `-I`: where C headers are looked for *)
  defines : string list;  (** `-D`: macros defined before every C header *)
  verify : bool;
      (** whether to run {!Core_check}, and raise if the types do not agree *)
  line_directives : bool;
      (** `-g`: whether the C has `#line`, so that a debugger shows the module
      *)
}

type failure = string
(** What went wrong outside the language: a file that cannot be read. *)

type file = {
  path : Path.t;  (** as it was reached *)
  text : string;
  tree : Ast.file;
  origin : Symbol.Body_id.origin;
  names : Modules.t;  (** what it declares, with its interface if it has one *)
}

type analysis = {
  root : file;
  files : file list;
      (** the root, and each file read for what it declares: the root's own
          interface and those of the modules it includes *)
  diagnostics : Source.Diagnostic.t list;  (** of the root only *)
  uses : Resolve.t;  (** of the root, and empty for a [.clmi] *)
  types : Interface.t;  (** of the root and of the modules it includes *)
  functions : Typed.fn list;  (** of the root *)
  header_places : C_headers.places Symbol.Map.t;
      (** where the names of the C headers it includes are *)
}
(** What an editor asks about a file. It is there when the file has errors. *)

val analyse :
  options ->
  open_files:(Path.t * string) list ->
  Path.t ->
  (analysis, failure) result
(** Check a [.clm] or a [.clmi]. A file in [open_files], which gives paths and
    texts, is read from there and need not exist. *)

val parse : options -> Path.t -> (unit outcome, failure) result
(** Only parse a [.clm] or a [.clmi]. *)

val resolve : options -> Path.t -> (unit outcome, failure) result
(** Resolve the names of the module in a [.clm] file, against the interfaces of
    the modules it includes. *)

val check : options -> Path.t -> (unit outcome, failure) result
(** The same, and type check it. *)

type lowered = {
  core : Core.t;
  files : Path.t list;  (** every file that was read, C headers too *)
}

val lower : options -> Path.t -> (lowered outcome, failure) result
(** Check a module and lower it to Core, against the interfaces of the modules
    it includes. *)

(** Whether a module is the one with the `main` that a program starts at. *)
type role = Module | Root

type compiled = { c : string; files : Path.t list  (** as in {!lowered} *) }

val compile : options -> role -> Path.t -> (compiled outcome, failure) result
(** Check a module and compile it to C, against the interfaces of the modules it
    includes. That of a [Root] ends with C's `main`. *)

val runtime : string
(** The C that every program needs once, whatever its modules. *)

val header : string
(** `clam.h`, which the C of every module and {!runtime} include. *)

type scanned = {
  implementation : Path.t;
  interfaces : Path.t list;
      (** the files that compiling it reads for the module's own interface and
          for each module it includes itself *)
}

val scan : Path.t -> (scanned list, failure) result
(** The modules of the program whose root is a [.clm] file, the root first. The
    files are only parsed. A module that cannot be found is left out, as
    compiling the one that includes it reports it. *)
