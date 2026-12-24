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

val file_error : string -> t

val warning :
  ?label:string ->
  ?notes:string list ->
  ?related:(Span.t * string) list ->
  Span.t ->
  string ->
  t

val start : t -> int
(** The offset a diagnostic is ordered by; a file-wide one comes first. *)

val sort_by_position : t list -> t list
(** Stable: diagnostics at the same position keep their order. *)

val shift : int -> t -> t
(** Move a diagnostic's spans forward by an offset. *)

val to_string : t -> string
val line_col : string -> int -> int * int
val render : file:string -> src:string -> t -> string
