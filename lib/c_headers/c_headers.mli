(** C headers as modules. *)

type t
(** What the headers read so far declare. All imports share one set of names: a
    function, a variable or a tag is the same thing whichever import it was
    reached through. *)

val create : unit -> t

val import :
  t ->
  search:string list ->
  directory:string ->
  string list ->
  (Modules.t, string list) result
(** The module of some headers, read together in the order given. [search] is
    the directories that a name in angle brackets is looked up in, and
    [directory] is where one with no brackets is looked up first. The strings of
    an [Error] say what is wrong with the headers. *)

val types : t -> Interface.t
(** Of everything in the modules given so far. *)
