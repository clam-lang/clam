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

type declaration
(** A `constexpr` declaration. Its type is read once for all the constants that
    it declares, when the first of them is evaluated, as it can name a constant
    below it. *)

val declared_type : declaration -> position:int -> Ty.slot option
(** [declared_type declaration ~position] is the place of the constant at
    [position] in [declaration], whose type is read now if it has not been. It
    is [None] while the type is being read, which happens only if it needs a
    constant of the same declaration:

    {v constexpr int[B] A = { 1 }, B = 1; v} *)

type waiting = {
  scope : Modules.t;  (** the names that the initializer sees *)
  declaration : declaration;
  position : int;  (** of the constant in [declaration], from 0 *)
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

val declaration : t -> (unit -> Ty.slot list) -> declaration
(** [declaration t read] is a declaration of the file whose type [read ()]
    reads, with the place of each constant that it declares, in order. *)

val read_types : t -> unit
(** [read_types t] reads the type of each declaration that no constant has
    needed, so that what is wrong with it is reported. That is one whose
    constants all have no value:

    {v constexpr Missing N; v} *)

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
