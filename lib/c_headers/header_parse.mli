(** Reads C that includes headers, with the options that find them. *)

type configuration = {
  include_paths : Path.t list;
  system_paths : Path.t list;
  defines : string list;
}
(** As {!C_headers.configuration}, which it is. *)

val with_unit :
  ?others:(Path.t * string) list ->
  configuration ->
  macros:Clang.macros ->
  warnings:string list ->
  path:Path.t ->
  string ->
  ('unit. 'unit Clang.unit_ -> 'a) ->
  'a option
(** As {!C_headers.with_unit}. *)

val describe : Path.t -> Clang.error -> string
(** [describe path error] is [error] for people, with where it is:

    {v tools.h:2: "UNIT is already defined" v}

    An error in the file at [path] is only its message. We made that file up, so
    a line of it means nothing to the reader. *)
