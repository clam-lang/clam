(** The parser's machinery: the token cursor, the event list a tree is built
    from, diagnostics, and the sets and loops the grammar shares.
    [docs/internals/parser.md] explains it. *)

exception Stuck of string
(** The parser looked at tokens too many times without consuming one. *)

type state
type mark

val make : Token.t list -> state
(** [make tokens] is a parser at the first of [tokens]. They must end with an
    end-of-file token, as the lexer's do. *)

val build : state -> Cst.t
(** [build st] is the tree that the events of [st] make. It raises if a node was
    not closed, or if there is not exactly one outermost node. *)

val diagnostics : state -> Source.Diagnostic.t list
(** [diagnostics st] is what has been reported, in the order it was. *)

(** {1 Tokens} *)

val nth : state -> int -> Token.kind
(** [nth st k] is the kind of the token [k] places after the current one, which
    is at 0. It burns fuel, as does all that looks at a token through it, such
    as [at] and [eat], and raises {!Stuck} when there is none left. *)

val current : state -> Token.t

val previous : state -> Token.kind option
(** [previous st] is the kind of the token before the current one, and [None] at
    the first token. *)

val at : state -> Token.kind -> bool
val at_eof : state -> bool

val joined : state -> int -> Token.kind -> bool
(** [joined st k kind] is whether the token [k] places after the current one is
    of [kind] and starts where the one before it ends, as the second [>] of [>>]
    does. *)

val advance : state -> unit
(** [advance st] reads the current token into the node that is open, and refills
    the fuel. It does nothing at the end of the file. *)

val advance_n : state -> int -> unit
(** [advance_n st n] is [advance st], [n] times. *)

val eat : state -> Token.kind -> bool
(** [eat st kind] reads the current token if it is of [kind], and is whether it
    was. *)

(** {1 Looking ahead}

    By position, for a scan that reads nothing. It burns no fuel, as it ends by
    itself. *)

val kind_at : state -> int -> Token.kind
(** [kind_at st position] is the kind of the token at [position], and the end of
    the file for a position past it. *)

val closing : state -> int -> int option
(** [closing st position] is the position of the bracket that closes the opening
    bracket at [position], and [None] if nothing closes it or it is not an
    opening bracket. A closing bracket closes the nearest open bracket of its
    kind, and the brackets left open inside that one are closed by nothing. *)

(** {1 Tree events} *)

val open_ : state -> mark
(** [open_ st] opens a node, which holds what is read until it is closed. The
    mark is for [close], which gives the node its kind. *)

val open_before : state -> mark -> mark
(** [open_before st m] opens a node that starts at [m], so that it holds what
    has been read since. This is how [a] in [a + b] gets a parent after it is
    read. The result is the mark of the new node. *)

val close : state -> mark -> Cst.kind -> mark
(** [close st m kind] closes the node opened at [m], as a [kind]. The result is
    [m] again, for an [open_before] that wraps the node. *)

val finish : state -> mark -> Cst.kind -> unit
(** [finish st m kind] is [close st m kind] for a node that nothing will wrap.
*)

val mark : state -> mark
(** [mark st] is where the next event goes: [open_before] it to wrap what is
    read from here. *)

val leaf : state -> Cst.kind -> mark
(** [leaf st kind] reads the current token into a node of its own, a [kind]. *)

val token_at : state -> mark -> int
(** [token_at st m] is the position of the first token read after [m]. *)

(** {1 Nesting} *)

val max_depth : int
(** How many levels of nesting are allowed. *)

val nested : state -> too_deep:(unit -> 'a) -> (unit -> 'a) -> 'a
(** [nested st ~too_deep parse] runs [parse], which can contain itself, one
    level deeper. Past the deepest level allowed an error is reported and
    [too_deep] is run in its place; it must skip what [parse] would have read.
*)

val skip_element : state -> mark
(** [skip_element st] skips an operand or an element of a list in an error tree:
    its brackets, and what follows up to a comma, a closing bracket, a [:] that
    belongs to what is around it, or the end of the statement. The result is the
    mark of the error tree. *)

(** {1 Diagnostics} *)

val pp_described : Format.formatter -> Token.kind -> unit
(** [pp_described ppf kind] prints a token of [kind] as a message names it: in
    backticks, or as [the name] and the name when it is spelled as a keyword, or
    as the end of the file. *)

val error :
  ?label:string ->
  ?notes:Source.Diagnostic.note list ->
  ?related:(Source.Span.t * string) list ->
  state ->
  string ->
  unit
(** [error st message] reports [message] at the current token. It is dropped if
    the last error was about the same token. *)

val error_at :
  ?label:string ->
  ?notes:Source.Diagnostic.note list ->
  ?related:(Source.Span.t * string) list ->
  state ->
  Source.Span.t ->
  string ->
  unit
(** [error_at st span message] is [error], at [span]. *)

val expected :
  ?notes:Source.Diagnostic.note list ->
  ?related:(Source.Span.t * string) list ->
  state ->
  string ->
  unit
(** [expected st what] reports that [what] was expected and the current token
    found. [what] goes into the message as it is, so a token in it has its own
    backticks. Nothing is skipped. *)

val expected_name : state -> string -> unit
(** [expected_name st what] is [expected st what], with a help about raw
    identifiers when a keyword is found. *)

val c_declarator :
  state ->
  Source.Span.t ->
  label:string ->
  notes:Source.Diagnostic.note list ->
  unit
(** [c_declarator st span ~label ~notes] reports the part of a declarator at
    [span], which C writes around or after the name, where the language writes
    the whole type before it. *)

val is_keyword : Token.kind -> bool

val not_supported_yet : state -> unit
(** [not_supported_yet st] reports that what the current token stands for is not
    supported yet. Nothing is skipped. *)

val expect : state -> Token.kind -> unit
(** [expect st kind] reads a token of [kind]. If the current token is another,
    it is reported and not skipped. *)

val expect_closing : state -> Token.kind -> Token.t -> unit
(** [expect_closing st kind opening] reads the closing bracket [kind]. If it is
    missing, the error also points at [opening], the bracket it should close,
    and if it is further on in the line, what is before it is skipped. *)

val expected_opening : state -> Token.kind -> unit
(** [expected_opening st kind] reports that the opening bracket [kind] is
    missing where a construct must have one. *)

val expected_member_name : state -> unit
val expected_eq : state -> unit

val expect_name : state -> string -> unit
(** [expect_name st what] reads a name, which [what] describes in the error if
    there is none. A keyword in its place is skipped, unless it starts a line or
    has a name after it and so seems to begin what comes next. *)

val expect_member_name : state -> unit

val skip_expected : state -> string -> unit
(** [skip_expected st what] is [expected st what], and skips the current token
    in an error tree. *)

val skip_expected_name : state -> string -> unit
(** [skip_expected_name st what] is [expected_name st what], and skips the
    current token in an error tree. *)

(** {1 Token text} *)

type range = { first : int; last : int }
(** Token positions, [first] included and [last] not. *)

val position : state -> int
(** [position st] is the position of the current token. *)

val span_of : state -> range -> Source.Span.t
(** [span_of st range] is the source from the first token of [range] to the
    last. For an empty range it is that of the token at [first]. *)

val pp_spelled : state -> Format.formatter -> range -> unit
(** [pp_spelled st ppf range] prints the tokens of [range] as they are written,
    with one space wherever the source has something between two of them. *)

val spelled : state -> range -> string
(** [spelled st range] is what [pp_spelled] prints. *)

(** {1 FIRST and recovery sets}

    A set named [_first] holds the kinds of token that what it is named after
    can start with. *)

val is_ident : Token.kind -> bool
val is_string : Token.kind -> bool
val basic_type_keyword : Token.kind -> bool

val storage_first : Token.kind -> bool
(** [storage_first kind] is whether [kind] is a keyword of a declaration that
    comes before its type, as [static]. *)

val type_only_first : Token.kind -> bool
(** [type_only_first kind] is whether [kind] starts a type and nothing else, as
    [int] and [const] do. A name does not. *)

val type_first : Token.kind -> bool
(** [type_first kind] is whether [kind] can start a type: [type_only_first], or
    a name. *)

val literal_first : Token.kind -> bool
val expr_first : Token.kind -> bool

val stmt_end : Token.kind -> bool
(** [stmt_end kind] is whether a declaration or statement ends at [kind]: a [;],
    a closing brace or the end of the file. *)

val recovery_keyword : Token.kind -> bool
(** [recovery_keyword kind] is whether [kind] is a keyword that starts a
    declaration or statement and nothing else. Skipping stops there, so that
    what it starts is still parsed. *)

val case_label_first : Token.kind -> bool

val list_recovery : Token.kind -> bool
(** [list_recovery kind] is whether a list with a mistake in it is given up at
    [kind], as at a closing bracket or a [recovery_keyword]. *)

(** {1 Recovery and lists} *)

val skip_until : state -> stop:(Token.kind -> bool) -> unit
(** [skip_until st ~stop] skips to a token that [stop] holds for and that is not
    inside brackets opened on the way, or to the end of the file. A closing
    bracket whose opening bracket was not skipped is skipped too, unless [stop]
    holds for it. *)

val skip_line : state -> stop:(Token.kind -> bool) -> unit
(** [skip_line st ~stop] skips the current token and the tokens after it on its
    line, up to one that [stop] holds for. *)

val junk : state -> string -> unit
(** [junk st what] is [expected st what], and skips the current token in an
    error tree, with the rest of what it starts: what is in its braces, or the
    tokens up to the end of the declaration or statement. *)

val junk_at : state -> mark -> string -> unit
(** [junk_at st m what] is [junk st what], with the node already open at [m] as
    the error tree. It closes the node. *)

val stray : state -> unit
(** [stray st] is [junk] with nothing reported, for what follows a token that
    [junk] reported. *)

val at_line_start : state -> bool
(** [at_line_start st] is whether the current token is on a later line than the
    token before it. The end of the file always counts as that, and the first
    token of the file never does. *)

val indented_past : state -> int -> bool
(** [indented_past st position] is whether the current token starts a line
    further to the right than the token at [position] does. Recovery takes it to
    belong to what starts there. *)

val continues_from : state -> int -> bool
(** [continues_from st position] is whether the current token is on the line of
    the token before it, or starts a line at least as far to the right as the
    token at [position] does. Recovery takes it to go with what starts there. *)

val expect_semi : ?rule:string -> state -> unit
(** [expect_semi ?rule st] reads the [;] that ends a declaration or statement.
    When it is missing at the end of a line, that is where it is reported, and
    nothing is skipped. [rule] is the message to give in place of what was
    found. *)

val bracketed : state -> (state -> 'a) -> 'a
(** [bracketed st body] reads an opening bracket, what [body] reads and the
    bracket that closes it, and is the result of [body]. It raises if the
    current token is not an opening bracket. A missing closing bracket is
    reported as [expect_closing] does. *)

val unopened_condition : state -> (state -> unit) -> unit
(** [unopened_condition st expression] reads the condition of an [if], a
    [switch] or a loop whose [(] is missing, which is reported. [expression]
    reads the expression, if one starts here, and the [)] is read if there is
    one. *)

val balanced : state -> unit
(** [balanced st] reads an opening bracket and everything up to the bracket that
    closes it. It does nothing at any other token. *)

(** What a list does after an element that no comma follows. *)
type missing_comma =
  | Next_element  (** skip to the next comma and go on *)
  | End_of_list

type emptiness = May_be_empty | Not_empty

(** Whether a comma may come before the closing bracket. It may not unless the
    caller says so, as C23 does for enumerators and braced initializers. *)
type trailing_comma = Trailing_allowed | Trailing_rejected

val element_after_comma : state -> close:Token.kind -> what:string -> unit
(** [element_after_comma st ~close ~what] is for after a comma in a list that
    has an element after every comma: it reports that [what] was expected if the
    closing bracket [close] is what follows. [delimited] does this itself. *)

type resync = Resynced | Not_resynced

val skip_to_comma : state -> close:Token.kind -> resync
(** [skip_to_comma st ~close] is for after an element that no comma follows and
    an error for it. When the next comma, or the [close] that ends the list, is
    further on in the line, it skips to it, reads it if it is the comma, and is
    [Resynced]. Otherwise nothing is skipped. *)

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
(** [delimited st ~close ~first ~what elem] reads a list in brackets, from the
    opening bracket to [close], with commas between its elements. [elem] reads
    an element, [first] is what one can start with and [what] describes one in
    an error. What cannot start an element is reported and skipped by [skip],
    which is [skip_expected] unless given. The other defaults are
    [Next_element], [Trailing_rejected] and [May_be_empty]. *)

(** {1 Shared grammar} *)

val path : state -> unit
(** [path st] reads [name] or [m::name], at the first name. *)
