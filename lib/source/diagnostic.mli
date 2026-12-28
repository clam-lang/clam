(** An error or a warning about a source text, as a value. A phase makes these
    and never prints them: [Report] draws them for a terminal, and the language
    server sends them to an editor.

    {1 The parts of a diagnostic}

    This declares `total` twice:

    {v
    int main() {
        int total = 1;
        int total = 2;
        return total;
    }
    v}

    Here is what is printed for it, with the name of the field that each part
    comes from. The frame is printed with box-drawing characters.

    {v
    error: the name `total` is declared multiple times       severity, message
        +- main.clm:3:9                                      location
      2 |      int total = 1;
        |          ----- previous declaration of `total` here     related
      3 |      int total = 2;
        |          ^^^^^ `total` redeclared here                  label
    v}

    The [^^^^^] is under the span of [location], which is where the mistake is.
    A [-----] is under each [related] span, another place that explains it.

    [notes] come last, below the source:

    {v
    error: mismatched types
        +- main.clm:7:14
      7 |      int* q = p;
        |               ^ expected `int*`, found `const int*`
        = note: a conversion cannot remove `const`
    v} *)

type severity = Error | Warning

(** Where a diagnostic points: a span of the file, or the file as a whole, as
    when it has no `main`. *)
type location = In_file | At of Span.t

(** What is said under the source. A help is something that the reader can
    change, such as "write `struct` in backticks to use it as a name". A note is
    any other fact. *)
type note = Note of string | Help of string

type t = {
  severity : severity;
  location : location;
  message : string;  (** what is wrong; it makes sense without the source *)
  label : string option;
      (** what is wrong at [location], shown beside its [^^^^^] *)
  notes : note list;
  related : (Span.t * string) list;
      (** other places in the same file, each with its label *)
}

(** {1 Making one} *)

val error :
  ?label:string ->
  ?notes:note list ->
  ?related:(Span.t * string) list ->
  Span.t ->
  string ->
  t
(** [error span message] is an error at [span]. *)

val not_implemented : Span.t -> string -> t
(** [not_implemented span what] is the error for a construct that is in the
    language, but that the compiler does not handle yet. [what] names it with
    its verb: with ["the order of pointers is"], the message is "the order of
    pointers is not implemented yet". *)

val undecided : note
(** The note "the language has not decided this yet". *)

val not_decided : ?notes:note list -> Span.t -> string -> t
(** [not_decided span what] is the error for a construct whose meaning the
    language has not settled, which [SPEC.md] marks as unspecified. [what] names
    it with its verb: with ["things are"], the message is "things are not
    supported". {!undecided} is added before the [notes]. *)

val redeclared : what:string -> string -> Span.t -> earlier:Span.t -> t
(** [redeclared ~what name span ~earlier] is the error for a second declaration
    of [name], at [span], where the first is at [earlier]. [what] is the kind of
    thing that it names, such as ["name"], ["member"] or ["label"]. The example
    at the top is [redeclared ~what:"name" "total"]. *)

val file_error : ?notes:note list -> string -> t
(** [file_error message] is an error about the file as a whole. *)

val warning :
  ?label:string ->
  ?notes:note list ->
  ?related:(Span.t * string) list ->
  Span.t ->
  string ->
  t
(** [warning span message] is a warning at [span]. *)

(** {1 Using one} *)

val is_error : t -> bool

val sort_by_position : t list -> t list
(** [sort_by_position diagnostics] puts them in the order of where their
    [location] starts. One about the whole file counts as at the start of it.
    Diagnostics that start at the same place keep their order. *)

val pp_note : Format.formatter -> note -> unit
(** Prints ["note: ..."] or ["help: ..."]. *)

val pp : Format.formatter -> t -> unit
(** Prints the severity, the span as offsets and the message on one line:
    ["error 40..45: the name `total` is declared multiple times"]. *)

val to_string : t -> string
(** What [pp] prints. *)

val render : file:string -> src:string -> t -> string
(** [render ~file ~src diagnostic] is one line without the label and the notes:
    ["main.clm:3:9: error: the name `total` is declared multiple times"]. [src]
    is the text that the diagnostic is about, and [file] the name to show for
    it. [Report.render] draws the whole diagnostic. *)
