(** What a phase reports as it goes. *)

type t

val create : unit -> t
val report : t -> Diagnostic.t -> unit
val report_all : t -> Diagnostic.t list -> unit

val report_at : t -> Span.t option -> (Span.t -> Diagnostic.t) -> unit
(** Report about a node by its span. One with no span has no token: it is
    missing, which the parser has reported. *)

val collecting : t -> (unit -> 'a) -> 'a * Diagnostic.t list
(** What a function gives, and what it reports, which is only given here. *)

val to_list : t -> Diagnostic.t list
(** In the order they were reported. *)
