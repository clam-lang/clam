(** C headers as modules. *)

type t
(** What the headers read so far declare. All imports share one set of names: a
    function, a variable or a tag is the same thing whichever import it was
    reached through. *)

val create : unit -> t

type configuration = {
  include_paths : string list;  (** as `-I` gives them, looked in first *)
  system_paths : string list;  (** where the C compiler looks by itself *)
  defines : string list;  (** as in {!C_include.t} *)
}

val import :
  t ->
  configuration ->
  directory:string ->
  string list ->
  (Modules.t, string list) result
(** The module of some headers, read together in the order given. [directory] is
    where one with no brackets is looked up first. The strings of an [Error] say
    what is wrong with the headers. *)

val combine :
  configuration ->
  root:string ->
  C_include.entity list ->
  (unit, string list) result
(** Whether one C file can include all that these need and have each mean what
    it does by itself. [root] is as for {!C_include.include_all}. *)

val files : t -> string list
(** Every header read so far, with those that other headers include. *)

val types : t -> Interface.t
(** Of everything in the modules given so far. *)
