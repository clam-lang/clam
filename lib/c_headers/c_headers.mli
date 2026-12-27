(** C headers as modules. *)

type t
(** What the headers read so far declare. All imports share one set of names: a
    function, a variable or a tag is the same thing whichever import it was
    reached through. *)

val create : unit -> t

type configuration = {
  include_paths : Path.t list;  (** as `-I` gives them, looked in first *)
  system_paths : Path.t list;  (** where the C compiler looks by itself *)
  defines : string list;  (** as in {!C_include.t} *)
}

val parse :
  ?others:(Path.t * string) list ->
  configuration ->
  warnings:string list ->
  path:Path.t ->
  string ->
  Clang.unit_ option
(** {!Clang.parse} for C that can include the headers. [warnings] is the options
    for those. *)

val import :
  t ->
  configuration ->
  directory:Path.t ->
  string list ->
  (Modules.t, string list) result
(** The module of some headers, read together in the order given. [directory] is
    where one with no brackets is looked up first. The strings of an [Error] say
    what is wrong with the headers. The same headers from the same directory are
    read once. *)

val combine :
  configuration ->
  root:Path.t ->
  C_include.entity list ->
  (unit, string list) result
(** Whether one C file can include all that these need and have each mean what
    it does by itself. [root] is as for {!C_include.include_all}. *)

val files : t -> Path.t list
(** Every header read so far, with those that other headers include. *)

type places = {
  declared : C_include.place;  (** the first time *)
  defined : C_include.place option;  (** if the headers have its definition *)
}

val places : t -> places Symbol.Map.t
(** Where each name in the modules given so far is. What a macro declares is
    where the macro is used. *)

val types : t -> Interface.t
(** Of everything in the modules given so far. *)
