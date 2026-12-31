(** How far the evaluation of each `constexpr` constant of a file is.
    [Interface] evaluates them on demand, as it defines its types, since one
    constant can name another below it:

    {v
    constexpr int HALF = LIMIT / 2;
    constexpr int LIMIT = 64;
    v}

    {v
    Waiting  ------->  Being_evaluated  ------->  Evaluated
              first                      its value
              needed                     is known
    v}

    [HALF] is asked for first. While it is [Being_evaluated], [LIMIT] is asked
    for, and is [Evaluated] at 64. Then [HALF] is, at 32. After `constexpr int A
    = A;`, [A] is asked for while it is [Being_evaluated], which is how a
    constant that needs itself is found. *)

type waiting = {
  scope : Modules.t;  (** the names that the initializer sees *)
  declared : Ty.slot;
  initializer_ : Ast.expr;
  name : Source.Span.t;  (** of the name that declares it *)
}

type progress =
  | Waiting of waiting
  | Being_evaluated of { name : Source.Span.t }
  | Evaluated of Interface_intf.Types.constant option
      (** [None] when what is wrong was reported *)

type t

val create : unit -> t

val wait : t -> Symbol.t -> waiting -> unit
(** [wait t symbol waiting] is for a constant that the file declares, whose
    value is not known yet. *)

val find : t -> Symbol.t -> progress option
(** [find t symbol] is how far [symbol] is, or [None] if it is not a constant of
    the file. *)

val set : t -> Symbol.t -> progress -> unit
(** [set t symbol progress] records that [symbol], which {!wait} was called
    with, is now as far as [progress]. *)

val declared : t -> Symbol.t list
(** [declared t] is each symbol that {!wait} was called with, in the order of
    the calls. *)
