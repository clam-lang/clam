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
    `lib.clm`, which is asked for when a name leads there and not before.

    {1 The arguments of an application}

    A type in the body of a functor is known by the arguments, and these can
    also be modules that stand for others. If `lib.clm` has `module s =
    int_ord;`, then the `Cell` of [cell(lib::s)] is that of [cell(int_ord)]:

    {v
    // user.clm                          // main.clm
    module own = cell(lib::s);           own::Cell* a = user::get();
    own::Cell* get();                    lib::u::C* b = lib::u::get();
    // lib.clm
    module s = int_ord;
    module u = user;
    v}

    Here `lib::u::get` is `user::get`. `lib.clm` knows what `s` is, so there it
    gives a pointer to the `Cell` of [cell(int_ord)], and in `user.clm` one to
    that of [cell(lib::s)]. For `main` they have to be one type. *)

type t

type error =
  | Defined_as_itself of Symbol.Module_id.t * string list
  | Type_defined_as_itself of Symbol.t
  | Argument_defined_as_itself of Symbol.Application.argument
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

val adt : t -> Symbol.Body_id.t -> Core.adt option
(** [adt t id] is what is in the struct [id], as far as it has been read. It is
    [None] for a struct that its C header does not define. *)

val with_real_arguments :
  t -> Core.adt Symbol.Body_id.Map.t -> Core.adt Symbol.Body_id.Map.t
(** [with_real_arguments t adts] is [adts] with each struct that a functor made
    under the id that {!mapper} gives it: what is there for the `Cell` of
    [cell(lib::s)] is that of [cell(int_ord)] after it. *)

val follow_all_of : t -> Symbol.Module_id.t -> unit
(** [follow_all_of t module_id] follows every name of [module_id] to its end,
    only to raise {!Failed} if one has none. *)
