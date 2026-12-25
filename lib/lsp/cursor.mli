(** What a name stands for. *)
type subject = Symbol of Symbol.t | Module of Modules.t

type t = { span : Source.Span.t; subject : subject }

val at : Driver.analysis -> int -> t option
(** The name at an offset of the root, or the one that ends there. Members and
    cases, whose names need types, are not found. *)
