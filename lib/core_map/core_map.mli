(** Goes through Core and puts other types, bodies and globals in it.

    An abstract type that turns out to be an `int` can be in every part of a
    function: in a variable, a cast, a step to a member, a null. To replace it,
    all of them have to be gone through. That is done here, once. {!Mono} says
    only what to put for what, in a {!mapper}.

    {1 Example}

    Say `s::Point` is to become `shape::Point`, and `s::sum` to become
    `shape::sum`. In these statements of Core

    {v
    s::Point own;
    s::Point* %1 = &own;
    int %2 = s::sum(%1);
    v}

    the mapper is asked about each part that is named on the right:

    {v
    Declare    own, which holds an Adt               body s::Point
    Declare    %1, which holds a Pointer to an Adt   body s::Point
               the place own, which has its slot     body s::Point
    Call       %2, which holds an int                nothing to ask
               the function s::sum                   global s::sum
               its signature, with an s::Point*      body s::Point
               %1, with its slot                     body s::Point
    v}

    `own` is there twice, as a local has its type with it wherever it is used.
    Both change in the same way, so they still agree.

    Statements, their order and their spans stay as they are. So do labels, the
    numbers of locals and the indexes of members. *)

type mapper = {
  abstract : Symbol.t -> Core.slot;
      (** What to put for an abstract type, as [int] for `Item`, which makes an
          `int*` of each `Item*`. It is a place that holds one: for a typedef of
          a C header with an alignment, each `Item` in a place gets that too. *)
  body : Symbol.Body_id.t -> Symbol.Body_id.t;
      (** which struct, union or enum union to put for one *)
  global : Core.global -> Core.global;
      (** which function or variable to put where one is used *)
  constant : Core.constant -> Core.constant;
      (** what to put for a constant, once the types and the function in it are
          replaced *)
}
(** What to put for each thing. For one that stays as it is, the function
    returns the same: a place with [Core.Abstract symbol], the id, the global or
    the constant.

    What [abstract] returns is put there as it is, and not gone through again.
    If there can be something to replace in it, [abstract] has to do that. *)

(** {1 What is used} *)

val slot : mapper -> Core.slot -> Core.slot
(** [slot mapper held] is [held] with each part of its type replaced, and with
    what the [abstract] of [mapper] says about a place that holds the type. If
    it gives an `alignas(16) struct desc` for `Key`:

    {v
    Key           alignas(16) struct desc
    Key[4]        alignas(16) struct desc[4]
    Key*          alignas(16) struct desc*        the pointer itself is as before
    v} *)

val ty : mapper -> Core.ty -> Core.ty
(** [ty mapper t] is [t] with each part of it replaced, however deep it is. The
    members of a struct are not a part of its type: see {!adt}. *)

val import : mapper -> Core.import -> Core.import
(** [import mapper declared] is the declaration of what [mapper] puts for the
    function or variable that [declared] is of, with its type replaced too. *)

(** {1 What the module defines}

    What is defined keeps its own id or symbol, also if [mapper] has another one
    for it. Only what is in it changes. The caller decides whether to keep the
    definition: [Mono] drops a struct that another one stands for. *)

val adt : mapper -> Core.adt -> Core.adt
(** [adt mapper struct_] is the struct, union or enum union [struct_], with the
    type of each member or payload replaced. *)

val body : mapper -> Core.body -> Core.body
(** [body mapper body] is [body], the members of a struct, a union or an enum
    union, with the type of each member or payload replaced. *)

val variable : mapper -> Core.variable -> Core.variable
(** [variable mapper v] is the variable [v], with its type replaced and what it
    starts as. *)

val fn : mapper -> Core.fn -> Core.fn
(** [fn mapper f] is the function [f], with its parameters, its result and its
    whole body replaced. *)
