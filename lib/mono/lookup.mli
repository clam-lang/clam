(** Finds what a name of a module with a module type really is, through as many
    modules as it takes.

    {v
    // lib.clmi                        // main.clm
    module s : Shape;                  module lib = #include "lib";
                                       module t : Shape = lib::s;
    // lib.clm
    module s = shape;

    t::sum   ---->   lib::s::sum   ---->   shape::sum
            main.clm               lib.clm
    v}

    The first step is known from the module itself. The second is only in
    `lib.clm`, which is asked for when a name leads there and not before. *)

type t

type error =
  | Defined_as_itself of Symbol.Module_id.t * string list
  | Not_available of Symbol.Module_id.t

exception Failed of error
(** Raised by every function below that follows a name. *)

val create :
  Realized.t ->
  implementation:(Symbol.Module_id.t -> Realized.t option) ->
  own:Symbol.Module_id.t ->
  t
(** [create realized ~implementation ~own] knows what is in [realized]. It calls
    [implementation] for another module than [own], at most once for each, when
    a name of a module in it is not in [realized]. *)

val global : t -> Symbol.t -> Core.global * C_include.entity option
(** [global t symbol] is the function or variable that [symbol] is, and the
    header that has it if that is one of C's. *)

val mapper : t -> Core_map.mapper
(** [mapper t] puts what each type, struct and global is in its place. *)

val is_replaced : t -> Symbol.Body_id.t -> bool
(** [is_replaced t id] is whether [id] stands for another struct, as the one of
    `s::Point` does for that of `shape::Point`. Nothing names it after
    {!mapper}. *)

val adt : t -> Symbol.Body_id.t -> Core.adt option
(** [adt t id] is what is in the struct [id], as far as it has been read. It is
    [None] for a struct that its C header does not define. *)

val follow_all_of : t -> Symbol.Module_id.t -> unit
(** [follow_all_of t module_id] follows every name of [module_id] to its end,
    only to raise {!Failed} if one has none. *)
