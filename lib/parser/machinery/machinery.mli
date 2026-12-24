(** The parser's machinery: the token cursor, the event list a tree is built
    from, diagnostics, backtracking, and the sets and loops the grammar shares.
    [docs/internals/parser.md] explains it. *)

exception Stuck of string
(** The parser looked at tokens too many times without consuming one. *)

type state
type mark

val make : Token.t list -> state
val build : state -> Cst.t
val diagnostics : state -> Source.Diagnostic.t list

(** {1 Tokens} *)

val nth : state -> int -> Token.kind
(** The kind of the token [k] places ahead. Burns fuel. *)

val current : state -> Token.t

val previous : state -> Token.kind option
(** The token before the current one. *)

val at : state -> Token.kind -> bool
val at_eof : state -> bool

val joined : state -> int -> Token.kind -> bool
(** Whether the token [k] places ahead has this kind and starts where the one
    before it ends, as the second [>] of [>>] does. *)

val advance : state -> unit
val advance_n : state -> int -> unit
val eat : state -> Token.kind -> bool

(** {1 Looking ahead}

    By position, for a scan that reads nothing. It burns no fuel, as it ends by
    itself. *)

val kind_at : state -> int -> Token.kind
(** The kind of the token at a position, and the end of the file for a position
    past it. *)

val closing : state -> int -> int option
(** The position of the bracket that closes the opening bracket at a position. A
    closing bracket closes the nearest open bracket of its kind, and the
    brackets left open inside that one are closed by nothing. *)

(** {1 Tree events} *)

val open_ : state -> mark
val open_before : state -> mark -> mark
val close : state -> mark -> Cst.kind -> mark
val finish : state -> mark -> Cst.kind -> unit

val mark : state -> mark
(** Where the next event goes: [open_before] it to wrap what is read from here.
*)

val leaf : state -> Cst.kind -> mark
(** A node holding just the current token. *)

val token_at : state -> mark -> int
(** The position of the first token read after a mark. *)

(** {1 Backtracking} *)

type checkpoint

val checkpoint : state -> checkpoint
(** Everything a parser changes as it reads: the token position, the length of
    the event list, the diagnostics, the fuel, the level of nesting the fuel was
    last refilled at, and whether nesting too deep has been reported. *)

val rollback : state -> checkpoint -> unit

val attempt : state -> (unit -> 'a option) -> 'a option
(** Run a parser speculatively. It is rolled back, leaving no events and no
    diagnostics, when it returns [None] or reports an error. *)

(** How an attempt ended: with its result, or at the position of the token it
    had reached when it was rolled back. *)
type 'a attempted = Succeeded of 'a | Stopped_at of int

val attempt_at : state -> (unit -> 'a option) -> 'a attempted
(** [attempt], saying how far a failed attempt read. When two readings both
    fail, the one that read further is the one to report. *)

val reporting : state -> bool
(** Whether an error is reported and does not end an attempt: outside one, and
    inside one after [commit]. *)

val commit : state -> unit
(** Called inside an attempt once what has been read can be nothing else. From
    here to the end of the attempt an error does what it did outside the
    attempt: it is reported, or, in an attempt inside another, it ends the
    attempt as before. A [None] result still rolls back. *)

val shield : state -> (unit -> 'a) -> 'a
(** Run a parser that [commit] must not reach: an expression inside a type that
    is being attempted, where a type keyword says nothing about the attempt. *)

(** What a memoised parser is asked for at a token position. *)
type rule = Bracketed_expr | Index_or_bound

val memoised : state -> rule -> (unit -> unit) -> unit
(** Run a parser whose result depends only on where it starts. What it read
    during an attempt is kept, and given back when the same rule is asked for at
    the same token, so that text read as a type and then again as an expression
    is not parsed twice at every level of nesting. Only a result with no error
    is kept; an error is remembered as ending an attempt. *)

(** {1 Nesting} *)

val max_depth : int
(** How many levels of nesting are allowed. *)

val nested : state -> too_deep:(unit -> 'a) -> (unit -> 'a) -> 'a
(** Run a parser that can contain itself, one level deeper. Past the deepest
    level allowed an error is reported and [too_deep] is run in its place; it
    must skip what the parser was at. *)

val skip_element : state -> mark
(** Skip an operand or an element of a list in an error tree: its brackets, and
    what follows up to a comma, a closing bracket or the end of the statement.
*)

(** {1 Diagnostics} *)

val pp_described : Format.formatter -> Token.kind -> unit
(** A token as a message names it: in backticks, or as [the name] and the name
    when it is spelled as a keyword, or as the end of the file. *)

val error :
  ?label:string ->
  ?notes:string list ->
  ?related:(Source.Span.t * string) list ->
  state ->
  string ->
  unit
(** An error at the current token. A second error at the same token is dropped.
*)

val error_at :
  ?label:string ->
  ?notes:string list ->
  ?related:(Source.Span.t * string) list ->
  state ->
  Source.Span.t ->
  string ->
  unit

val expected :
  ?notes:string list ->
  ?related:(Source.Span.t * string) list ->
  state ->
  string ->
  unit

val expected_name : state -> string -> unit
(** [expected], with a note about raw identifiers when a keyword is found. *)

val is_keyword : Token.kind -> bool
val not_supported_yet : state -> unit
val expect : ?what:string -> state -> Token.kind -> unit
val expect_closing : state -> Token.kind -> Token.t -> unit

val expected_opening : state -> Token.kind -> unit
(** The opening bracket that is missing where a construct must have one. *)

val expected_member_name : state -> unit
val expected_eq : state -> unit
val skip_expected : state -> string -> unit
val skip_expected_name : state -> string -> unit

(** {1 Token text} *)

type range = { first : int; last : int }
(** Token positions, [first] included and [last] not. *)

val position : state -> int
val span_of : state -> range -> Source.Span.t

val pp_spelled : state -> Format.formatter -> range -> unit
(** The tokens of a range as they are written, with one space wherever the
    source has something between two of them. *)

val spelled : state -> range -> string
(** What [pp_spelled] prints. *)

(** {1 FIRST and recovery sets} *)

val is_ident : Token.kind -> bool
val is_string : Token.kind -> bool
val basic_type_keyword : Token.kind -> bool

val storage_first : Token.kind -> bool
(** A keyword of a declaration that comes before its type, as [static]. *)

val type_only_first : Token.kind -> bool
val type_first : Token.kind -> bool
val literal_first : Token.kind -> bool
val expr_first : Token.kind -> bool
val stmt_end : Token.kind -> bool
val recovery_keyword : Token.kind -> bool
val case_label_first : Token.kind -> bool
val list_recovery : Token.kind -> bool

(** {1 Recovery and lists} *)

val skip_until : state -> stop:(Token.kind -> bool) -> unit
(** Skip to a token that [stop] holds for and that is not inside brackets opened
    on the way. A closing bracket whose opening bracket was not skipped ends it
    too. *)

val skip_line : state -> stop:(Token.kind -> bool) -> unit
(** Skip the current token and the tokens after it on its line, up to one that
    [stop] holds for. *)

val junk : state -> string -> unit
(** Report the current token and skip it in an error tree, with the rest of what
    it starts. *)

val junk_at : state -> mark -> string -> unit
(** [junk], into a node already open. *)

val stray : state -> unit
(** [junk] with nothing reported: what follows a token that [junk] reported. *)

val at_line_start : state -> bool
(** Whether the current token is the first of its line. *)

val indented_past : state -> int -> bool
(** Whether the current token starts a line further to the right than the token
    at a position does. Recovery takes it to belong to what starts there. *)

val continues_from : state -> int -> bool
(** Whether the current token is on the line of the token before it, or starts a
    line at least as far to the right as the token at a position does. Recovery
    takes it to go with what starts there. *)

val expect_semi : ?rule:string -> state -> unit
(** The [;] that ends a declaration or statement. When it is missing at the end
    of a line, that is where it is reported, and nothing is skipped. [rule] is
    the message to give in place of what was found. *)

val balanced : state -> unit
(** A bracket and everything up to the bracket that closes it. *)

(** What a list does after an element that no comma follows. *)
type missing_comma =
  | Next_element  (** skip to the next comma and go on *)
  | End_of_list

type emptiness = May_be_empty | Not_empty

(** Whether a comma may come before the closing bracket. It may not unless the
    caller says so, as C23 does for enumerators and braced initializers. *)
type trailing_comma = Trailing_allowed | Trailing_rejected

val element_after_comma : state -> close:Token.kind -> what:string -> unit
(** After a comma in a list that has an element after every comma: report the
    closing bracket if it is what follows. [delimited] does this itself. *)

type resync = Resynced | Not_resynced

val skip_to_comma : state -> close:Token.kind -> resync
(** After an element that no comma follows and an error for it: when the next
    comma or the end of the list is further on in the line, skip to it and read
    the comma. *)

val delimited :
  ?skip:(state -> string -> unit) ->
  ?missing_comma:missing_comma ->
  ?trailing_comma:trailing_comma ->
  ?emptiness:emptiness ->
  state ->
  close:Token.kind ->
  first:(Token.kind -> bool) ->
  what:string ->
  (state -> unit) ->
  unit
(** [open elem, elem close], at the opening bracket. What cannot start an
    element is reported by [skip], which is [skip_expected] unless given. *)

(** {1 Shared grammar} *)

val path : state -> unit
(** [name] or [m::name], at the first name. *)
