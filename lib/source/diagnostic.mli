type severity = Error | Warning

(** Where a diagnostic points: a span of the file, or the file as a whole. *)
type location = In_file | At of Span.t

type t = {
  severity : severity;
  location : location;
  message : string;
  label : string option;  (** shown on the span *)
  notes : string list;
  related : (Span.t * string) list;
}

val error :
  ?label:string ->
  ?notes:string list ->
  ?related:(Span.t * string) list ->
  Span.t ->
  string ->
  t

val not_implemented : Span.t -> string -> t
(** A construct of the language that the compiler does not handle yet. The text
    names it, with its verb: ["type definitions are"]. *)

val not_decided : ?notes:string list -> Span.t -> string -> t
(** A construct whose meaning the language has not settled. The text names it,
    with its verb, as for {!not_implemented}. *)

val file_error : string -> t

val warning :
  ?label:string ->
  ?notes:string list ->
  ?related:(Span.t * string) list ->
  Span.t ->
  string ->
  t

val is_error : t -> bool

val start : t -> int
(** The offset a diagnostic is ordered by; a file-wide one comes first. *)

val sort_by_position : t list -> t list
(** Stable: diagnostics at the same position keep their order. *)

val shift : int -> t -> t
(** Move a diagnostic's spans forward by an offset. *)

val pp_severity : Format.formatter -> severity -> unit

val pp : Format.formatter -> t -> unit
(** The severity, the span as offsets and the message, on one line. *)

val to_string : t -> string
(** What [pp] prints. *)

val line_col : string -> int -> int * int
(** The line and column, both from 1, of an offset in a source text. *)

val render : file:string -> src:string -> t -> string
(** [file:line:col: severity: message], with no label or note. *)
