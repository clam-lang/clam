(** The diagnostics that a phase has reported so far. A phase makes one when it
    starts, adds to it as it goes, and returns {!to_list} with its result. *)

type t

val create : unit -> t

val report : t -> Diagnostic.t -> unit
(** [report t diagnostic] adds [diagnostic]. *)

val report_all : t -> Diagnostic.t list -> unit
(** [report_all t diagnostics] adds [diagnostics], in their order. *)

val report_at : t -> Span.t option -> (Span.t -> Diagnostic.t) -> unit
(** [report_at t span diagnostic] adds [diagnostic span], for a mistake in a
    node of the tree with that span.

    It adds nothing if [span] is [None]. Such a node has no token: it is missing
    from the source, which the parser has reported already. *)

val collecting : t -> (unit -> 'a) -> 'a * Diagnostic.t list
(** [collecting t f] runs [f] and gives its result with what it reported to [t].
    Those diagnostics are not left in [t], so the caller decides what to do with
    them.

    A `defer` is an example. Its statement is checked once for each way out of
    the block, and the same mistake is found each time:

    {v
    collecting t check_at_first_return     ->  [ mistake ]  \
    collecting t check_at_second_return    ->  [ mistake ]   > report it once
    collecting t check_at_end_of_block     ->  [ mistake ]  /
    v} *)

val to_list : t -> Diagnostic.t list
(** [to_list t] is every diagnostic, in the order they were reported. *)
