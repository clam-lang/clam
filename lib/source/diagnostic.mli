type severity = Error | Warning

(** Where a diagnostic points: a span of the file, or the file as a whole. *)
type location = In_file | At of Span.t

(** What is said under the source. A help is something that the reader can
    change, and a note is any other fact. *)
type note = Note of string | Help of string

type t = {
  severity : severity;
  location : location;
  message : string;
  label : string option;  (** shown on the span *)
  notes : note list;
  related : (Span.t * string) list;
}

val error :
  ?label:string ->
  ?notes:note list ->
  ?related:(Span.t * string) list ->
  Span.t ->
  string ->
  t

val not_implemented : Span.t -> string -> t
(** A construct of the language that the compiler does not handle yet. The text
    names it, with its verb: ["type definitions are"]. *)

val undecided : note

val not_decided : ?notes:note list -> Span.t -> string -> t
(** A construct whose meaning the language has not settled. The text names it,
    with its verb, as for {!not_implemented}. The note {!undecided} is added. *)

val redeclared : what:string -> string -> Span.t -> earlier:Span.t -> t
(** Of a second declaration of a name, which is a [what]. *)

val file_error : ?notes:note list -> string -> t

val warning :
  ?label:string ->
  ?notes:note list ->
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

val pp_note : Format.formatter -> note -> unit
val pp_severity : Format.formatter -> severity -> unit

val pp : Format.formatter -> t -> unit
(** The severity, the span as offsets and the message, on one line. *)

val to_string : t -> string
(** What [pp] prints. *)

val render : file:string -> src:string -> t -> string
(** [file:line:col: severity: message], with no label or note. *)
