(** What clang finds in the C of a module that is about the program, as warnings
    about the module. *)

val diagnostics :
  C_headers.configuration ->
  root:Path.t ->
  header:string ->
  Source_map.t ->
  string ->
  Source.Diagnostic.t list
(** For the C, which has the headers it includes looked up from [root], and
    [header] as its [clam.h]. What clang says several times about one part of
    the source, as about each copy of a deferred statement, is given once. This
    raises if clang finds an error, or something about no part of the source:
    either is a mistake in the compiler. *)
