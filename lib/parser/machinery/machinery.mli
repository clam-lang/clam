(** What every part of the grammar is written with: reading tokens, building the
    tree, reporting what is wrong, and going on after a mistake.

    The grammar itself is in [lib/parser]: [Expr] knows what an expression is,
    [Stmt] what a statement is. They read the tokens of a file from left to
    right through the functions here, on one {!state}. Nothing here knows the
    grammar, but for {!path}.

    {1:events How a tree is built}

    A grammar function does not return a tree. It says what it is doing, and
    each thing it says is added to a list of {e events}: a node opens, the next
    token is read, a node closes. [build] makes the tree of them at the end.

    This is because of expressions. In `a + b * c`, that `a` is the left side of
    a `+` is known only once `a` has been read. So its parent is opened
    afterwards, before a place that was marked earlier.

    These calls read `a + b * c`. ([Expr] also puts a [Path] in each [EPath],
    left out here.)

    {v
    call                               reads  events it adds
    ---------------------------------  -----  -------------------------------
    a = leaf st EPath                  a      0 Open EPath  1 Advance  2 Close
    sum = open_before st a                    3 Wrap ?, goes before 0
    advance st                         +      4 Advance
    b = leaf st EPath                  b      5 Open EPath  6 Advance  7 Close
    product = open_before st b                8 Wrap ?, goes before 5
    advance st                         *      9 Advance
    leaf st EPath                      c      10 Open EPath 11 Advance 12 Close
    close st product EBinary                  13 Close, and 8 is an EBinary
    close st sum EBinary                      14 Close, and 3 is an EBinary
    v}

    The [?] is the kind of the node. It is not known when the node is opened,
    and [close] fills it in. This is how the tree grows:

    {v
    a read      sum opened     b read,          c read,
                before a       product opened   both closed
                               before b

      a             ?              ?              EBinary
                    |            / | \            /  |  \
                    a           a  +  ?          a   +   EBinary
                                      |                  /  |  \
                                      b                 b   *   c
    v}

    No event is moved to make room for a [Wrap]: it is added at the end of the
    list, and event 0 remembers that 3 goes before it. [build] goes through the
    list in the order 3 0 1 2 4 8 5 6 7 9 10 11 12 13 14. The tree, as
    [Cst.Dump] prints it, is:

    {v
    EBinary
      EPath 'a'
      '+'
      EBinary
        EPath 'b'
        '*'
        EPath 'c'
    v}

    {1:fuel Why the parser cannot loop forever}

    A loop in the grammar goes wrong when what it repeats reads nothing: the
    same token is there again, and again. Such a loop has to look at the token
    each time, so looking is what is limited:

    {v
    at a token                   fuel is 256
      |
      +-- nth, at, eat:  fuel goes down by 1 ---- none left ---> Stuck
      |
      +-- advance:       the next token, and fuel is 256 again
    v}

    [Stuck] is a bug in the parser, whatever the program was. A correct grammar
    looks at a few tokens and then reads one, and a file has only so many.

    The end of the file is never read, so a loop that forgets to stop there is
    stuck too. Leaving a level of nesting also refills the fuel, but only the
    first time since a token was read: see {!nested}.

    {1:recovery What happens at a mistake}

    One mistake should give one message, and what comes after it should still be
    read. In this program a `;` is where a `,` should be:

    {v
    int g(int a, int b);

    int f(int a, int b) {
        return g(a; b);
    }
    v}

    [Expr] reads the arguments with [delimited]:

    {v
    g ( a ; b ) ;
      ^ ^ ^   ^
      | | |   4. the `)` is read, and the list is complete
      | | 3. neither `,` nor `)`: report it. Is there one further on in this
      | |    line? Yes, the `)`. Skip up to it, with `; b` in an ErrorTree.
      | 2. [elem] reads an argument
      1. the bracket is read
    v}

    There is one message, about the `;`, and no token is lost:

    {v
    error: expected `,` or `)`, found `;`

    ECall
      EPath
        Path 'g'
      ArgList
        '('
        EPath
          Path 'a'
        ErrorTree ';' 'b'
        ')'
    v}

    Two rules hold for every mistake:

    - A second error about the token that the last one was about is dropped.
      When a missing piece is noticed by a rule and then by the rule around it,
      that is one message.
    - How a program is laid out, in lines and columns, is looked at only after
      an error. It never changes how a correct program is read.

    [docs/internals/parser.md] lists every rule of recovery. *)

exception Stuck of string
(** The parser looked at tokens 256 times without reading one. See
    {!section-fuel}. *)

type state
(** A parser in the middle of a file: its tokens, which of them is next, the
    events so far, what has been reported and the fuel that is left. The
    functions here change it. *)

type mark
(** A place in the events. That of an open node is what [close] needs, and that
    of a complete one is what [open_before] needs to wrap it. *)

val make : Token.t list -> state
(** [make tokens] is a parser at the first of [tokens]. They must end with an
    end-of-file token, as the lexer's do. *)

val build : state -> Cst.t
(** [build st] is the tree that the events of [st] make. It raises if a node was
    not closed, or if there is not exactly one outermost node. *)

val diagnostics : state -> Source.Diagnostic.t list
(** [diagnostics st] is what has been reported, in the order it was. *)

(** {1 Tokens}

    The {e current} token is the next one to read. *)

val nth : state -> int -> Token.kind
(** [nth st k] is the kind of the token [k] places after the current one, which
    is at 0. Past the end of the file it is the end of the file.

    It burns fuel, as does all that looks at a token through it, such as [at]
    and [eat], and raises {!Stuck} when there is none left. *)

val current : state -> Token.t

val previous : state -> Token.kind option
(** [previous st] is the kind of the token before the current one, and [None] at
    the first token. *)

val at : state -> Token.kind -> bool
val at_eof : state -> bool

val joined : state -> int -> Token.kind -> bool
(** [joined st k kind] is whether the token [k] places after the current one is
    of [kind] and starts where the one before it ends.

    `>>` is two tokens, since in `Vec<Vec<int>>` each closes a list. At the
    first [>] of `a >> 1`, [joined st 1 Gt] is true, and the two are a shift. In
    `a > > 1` it is false. *)

val advance : state -> unit
(** [advance st] reads the current token into the node that is open, and refills
    the fuel. It does nothing at the end of the file. *)

val advance_n : state -> int -> unit
(** [advance_n st n] is [advance st], [n] times. *)

val eat : state -> Token.kind -> bool
(** [eat st kind] reads the current token if it is of [kind], and is whether it
    was. *)

(** {1 Looking ahead}

    By position, for a scan that reads nothing. The first token of the file is
    at position 0. It burns no fuel, as such a scan goes forward and ends by
    itself. *)

val kind_at : state -> int -> Token.kind
(** [kind_at st position] is the kind of the token at [position], and the end of
    the file for a position past it. *)

val types_ahead : state -> Type_ahead.t
(** [types_ahead st] is what [Lookahead] knows of the types in the file. *)

val closing : state -> int -> int option
(** [closing st position] is the position of the bracket that closes the opening
    bracket at [position]. It is [None] if nothing closes it, or if there is no
    opening bracket at [position].

    A closing bracket closes the nearest open bracket of its kind. The brackets
    left open inside that one are closed by nothing:

    {v
    position  0  1  2          position  0  1  2  3  4  5
    token     (  [  )          token     {  (  [  }  ]  )
              |     |                    |        |
              +-----+                    +--------+
    `[` is not closed          `(` and `[` are not closed
    v}

    The answers are all found by [make], so asking is one step however far away
    the bracket is. *)

(** {1 Tree events}

    {!section-events} shows these at work. *)

val open_ : state -> mark
(** [open_ st] opens a node, which holds what is read until it is closed. The
    mark is for [close], which gives the node its kind. *)

val open_before : state -> mark -> mark
(** [open_before st m] opens a node that starts at [m], so that it holds what
    has been read since. The nodes opened since [m] must be closed. This is how
    `a` in `a + b` gets a parent after it is read. The result is the mark of the
    new node.

    It can be done again to the same [m], and each time the new node goes around
    the ones before. *)

val close : state -> mark -> Cst.kind -> mark
(** [close st m kind] closes the node opened at [m], as a [kind]. It must be the
    last one opened that is not closed. The result is [m] again, for an
    [open_before] that wraps the node.

    The kind is given only here because it is often not known before: an index,
    `xs[a]`, and a slice, `xs[a..b]`, start the same. *)

val finish : state -> mark -> Cst.kind -> unit
(** [finish st m kind] is [close st m kind] for a node that nothing will wrap.
*)

val mark : state -> mark
(** [mark st] is where the next event goes: [open_before] it to wrap what is
    read from here. It is for something that may turn out to need a node, or
    not. *)

val leaf : state -> Cst.kind -> mark
(** [leaf st kind] reads the current token into a node of its own, a [kind]. *)

val first_token_position : state -> mark -> int
(** [first_token_position st m] is the position of the first token read after
    [m]. For the mark of a node that is the first token in it. *)

(** {1 Nesting}

    A rule that contains itself, as an expression contains the one in its
    parentheses, calls itself once for each level. The levels are counted, so
    that a program with a million `(` gets a message and does not run out of
    stack. *)

val max_depth : int
(** How many levels of nesting are allowed. *)

val nested : state -> too_deep:(unit -> 'a) -> (unit -> 'a) -> 'a
(** [nested st ~too_deep parse] runs [parse], which can contain itself, one
    level deeper. Past the deepest level allowed it reports `nesting limit
    reached` and runs [too_deep] in its place, which must skip what [parse]
    would have read.

    The report is made once, until the level above the deepest is left: in `(((
    a + b )))` with `a` too deep, `b` is as deep, and that is one mistake.

    Leaving a level refills the fuel, if it is the first time since a token was
    read that the parser is this far out. After `((((` and then the end of the
    file, each level looks at the end of the file on its way out, and that is no
    loop. *)

val skip_element : state -> mark
(** [skip_element st] skips an operand or an element of a list in an error tree:
    its brackets, and what follows up to a comma, a closing bracket, a [:] that
    belongs to what is around it, or the end of the statement. The result is the
    mark of the error tree.

    At the start of `(x) ? y : z, w` it skips up to the comma, since the `?`
    that it skipped has the `:`. At the start of `(x) : z` it stops at the `:`,
    which is for a `?` before it. *)

(** {1 Diagnostics}

    What reports an error reads nothing: the current token stays the same. *)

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
(** [error_at st span message] reports [message] at [span]. It is dropped if the
    last error was about the same [span]. *)

val expected :
  ?notes:Source.Diagnostic.note list ->
  ?related:(Source.Span.t * string) list ->
  state ->
  string ->
  unit
(** [expected st what] reports that [what] was expected and the current token
    found: `expected an expression, found `;``. [what] goes into the message as
    it is, so a token in it has its own backticks. *)

val expected_name : state -> string -> unit
(** [expected_name st what] is [expected st what], with a help about raw
    identifiers when a keyword is found: a name can be spelled as a keyword if
    it is written in backticks. *)

val c_declarator :
  state ->
  Source.Span.t ->
  label:string ->
  notes:Source.Diagnostic.note list ->
  unit
(** [c_declarator st span ~label ~notes] reports the part of a declarator at
    [span], which C writes around or after the name, where the language writes
    the whole type before it: the `[16]` of `int buf[16];`, which is `int[16]
    buf;`. *)

val is_keyword : Token.kind -> bool

val not_supported_yet : state -> unit
(** [not_supported_yet st] reports that what the current token stands for is not
    supported yet, as `_Atomic`. *)

(** {1 Reading what must be there} *)

val expect : state -> Token.kind -> unit
(** [expect st kind] reads a token of [kind]. If the current token is another,
    it is reported and not skipped. *)

val expect_closing : state -> Token.kind -> Token.t -> unit
(** [expect_closing st kind opening] reads the closing bracket [kind]. If it is
    missing, the error also points at [opening], the bracket it should close,
    and if it is further on in the line, what is before it is skipped.

    `xs[0 0]` is one error: the second `0` goes into an error tree, and the
    closing bracket is read. *)

val expected_opening : state -> Token.kind -> unit
(** [expected_opening st kind] reports that the opening bracket [kind] is
    missing where a construct must have one. *)

val expected_member_name : state -> unit
val expected_eq : state -> unit

val expect_name : state -> string -> unit
(** [expect_name st what] reads a name, which [what] describes in the error if
    there is none.

    A keyword in its place was most likely meant as the name, and is skipped:
    the `type` of `p.type = 1;`. It is left when it seems to begin what comes
    next: when it starts a line, or has a name after it as in `.c(int x)`. *)

val expect_member_name : state -> unit

val skip_expected : state -> string -> unit
(** [skip_expected st what] is [expected st what], and skips the current token
    in an error tree. *)

val skip_expected_name : state -> string -> unit
(** [skip_expected_name st what] is [expected_name st what], and skips the
    current token in an error tree. *)

(** {1 Token text}

    For a message that shows a part of the program, such as `write `int[16]
    buf``. *)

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
    can start with. The grammar asks these to know what it is looking at. *)

val is_ident : Token.kind -> bool
val is_string : Token.kind -> bool

val basic_type_keyword : Token.kind -> bool
(** [basic_type_keyword kind] is whether [kind] is one of the keywords that name
    an arithmetic type or `void`, alone or in a run, as in `unsigned long`. *)

val storage_first : Token.kind -> bool
(** [storage_first kind] is whether [kind] is a keyword of a declaration that
    comes before its type, as `static`. *)

val type_only_first : Token.kind -> bool
(** [type_only_first kind] is whether [kind] starts a type and nothing else, as
    `int` and `const` do. A name does not. *)

val type_first : Token.kind -> bool
(** [type_first kind] is whether [kind] can start a type: [type_only_first], or
    a name. *)

val literal_first : Token.kind -> bool

val expr_first : Token.kind -> bool
(** [expr_first kind] is whether [kind] can start an expression. A [{] can, for
    a braced initializer. *)

val stmt_end : Token.kind -> bool
(** [stmt_end kind] is whether a declaration or statement ends at [kind]: a [;],
    a closing brace or the end of the file. *)

val recovery_keyword : Token.kind -> bool
(** [recovery_keyword kind] is whether [kind] is a keyword that starts a
    declaration or statement and nothing else, as `return`, `static` and `type`.
    Skipping stops there, so that what it starts is still parsed.

    `int` is not one, since it can also be in the middle of what is skipped. *)

val case_label_first : Token.kind -> bool

val list_recovery : Token.kind -> bool
(** [list_recovery kind] is whether a list with a mistake in it is given up at
    [kind], as at a closing bracket or a [recovery_keyword]. *)

(** {1 Skipping}

    Skipped tokens stay in the tree. {!skip_unexpected}, {!skip_unexpected_into}
    and {!skip_unreported} put them in an error tree. [skip_until] and
    [skip_line] put them in the node that is open.

    All but [skip_line] go over brackets with what is in them. A [(] that is not
    closed ends at a [recovery_keyword]. *)

val skip_until : state -> stop:(Token.kind -> bool) -> unit
(** [skip_until st ~stop] skips to a token that [stop] holds for and that is not
    inside brackets opened on the way, or to the end of the file. When [stop] is
    for a comma, it goes to the second one in `f(a, b), c`.

    A closing bracket whose opening bracket was not skipped is skipped too,
    unless [stop] holds for it. *)

val skip_line : state -> stop:(Token.kind -> bool) -> unit
(** [skip_line st ~stop] skips the current token and the tokens after it on its
    line, up to one that [stop] holds for. *)

val skip_unexpected : state -> string -> unit
(** [skip_unexpected st what] is [expected st what], and skips the current token
    in an error tree, with the rest of what it starts: what is in its braces, or
    the tokens up to the end of the declaration or statement.

    For `%%%% x;` at file level it reports the first `%` and skips through the
    `;`, as the ErrorTree ['%' '%' '%' '%' 'x' ';']. *)

val skip_unexpected_into : state -> mark -> string -> unit
(** [skip_unexpected_into st m what] is [skip_unexpected st what], with the node
    already open at [m] as the error tree. It closes the node. *)

val skip_unreported : state -> unit
(** [skip_unreported st] is [skip_unexpected] with nothing reported, for what
    follows a token that [skip_unexpected] reported. *)

(** {1 Layout}

    Once there is an error, how the program is laid out says what was meant.
    Here the [{] after `f(int a)` is missing, and the two lines that are further
    to the right than `int` are taken for the body:

    {v
    int f(int a)
        a += 1;
        return a;
    }
    v} *)

val at_line_start : state -> bool
(** [at_line_start st] is whether the current token is on a later line than the
    token before it. The end of the file always counts as that, and the first
    token of the file never does. *)

val indented_past : state -> int -> bool
(** [indented_past st position] is whether the current token starts a line
    further to the right than the token at [position]. Recovery takes it to
    belong to what starts there, as `a` in the second line above belongs to `f`.
*)

val continues_from : state -> int -> bool
(** [continues_from st position] is whether the current token is on the line of
    the token before it, or starts a line at least as far to the right as the
    token at [position]. Recovery takes it to go with what starts there. In a
    `struct`, a `static` that is in line with the first member is one of the
    members, and one further to the left comes after a missing [}]. *)

(** {1 Ends, brackets and lists} *)

val expect_semi : ?rule:string -> state -> unit
(** [expect_semi ?rule st] reads the [;] that ends a declaration or statement.
    [rule] is the message to give in place of what was found.

    What is done when it is missing depends on what is there:

    {v
    written              the error is     and then
    -------------------  ---------------  --------------------------------------
    int b = a            after the `a`    nothing is skipped: the next line is
    return b;                             read as it is written

    int b = a 1 2;       at the `1`       `1 2` is skipped, and the `;` is read

    a = 1 };             at the `}`       the `}` is skipped, as the `{` is on
                                          an earlier line: it is a slip

    if (int x = 1, y)    at the `)`       nothing is skipped: the `)` belongs to
                                          the `if`
    v} *)

val bracketed : state -> (state -> 'a) -> 'a
(** [bracketed st body] reads an opening bracket, what [body] reads and the
    bracket that closes it, and is the result of [body]. It raises if the
    current token is not an opening bracket. A missing closing bracket is
    reported as [expect_closing] does. *)

val unopened_condition : state -> (state -> unit) -> unit
(** [unopened_condition st expression] reads the condition of an `if`, a
    `switch` or a loop whose [(] is missing, as in `if n > 0) return;`, which is
    reported. [expression] reads the expression, if one starts here, and the [)]
    is read if there is one. A [{] is taken to start the body and not an
    expression. *)

val balanced : state -> unit
(** [balanced st] reads an opening bracket and everything up to the bracket that
    closes it. It does nothing at any other token. A missing closing bracket is
    reported as [expect_closing] does. *)

(** What a list does after an element that no comma follows. *)
type missing_comma =
  | Next_element  (** skip to the next comma and go on, as in `f(a 1, b)` *)
  | End_of_list
      (** for `<...>`, where a missing `>` is more likely: `Vec<int v;` is a
          `Vec<int>` and then a `v` *)

(** Whether a list needs an element: `f()` has none, and [enum { }] is an error.
*)
type emptiness = May_be_empty | Not_empty

(** Whether a comma may come before the closing bracket. It may not unless the
    caller says so, as C23 does for enumerators and braced initializers. *)
type trailing_comma = Trailing_allowed | Trailing_rejected

val element_after_comma : state -> close:Token.kind -> what:string -> unit
(** [element_after_comma st ~close ~what] is for after a comma in a list that
    has an element after every comma: it reports that [what] was expected if the
    closing bracket [close] is what follows, as in `g(a, )`. [delimited] does
    this itself. *)

(** Whether a list can go on after a mistake in it. *)
type resync = Resynced | Not_resynced

val skip_to_comma : state -> close:Token.kind -> resync
(** [skip_to_comma st ~close] is for after an element that no comma follows and
    an error for it. When the next comma, or the [close] that ends the list, is
    further on in the line, it skips to it, reads it if it is the comma, and is
    [Resynced]. Otherwise nothing is skipped.

    After the `a` of `g(a 1, 2)` it skips the `1` and reads the comma, and the
    list goes on with the `2`. *)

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
    opening bracket to [close], with commas between its elements: `(a, b)`,
    `<int, T>` or [{ RED, GREEN }].

    [elem] reads an element, [first] is what one can start with and [what]
    describes one in an error, as [an argument].

    What cannot start an element is reported and skipped by [skip], which is
    [skip_expected] unless given. The other defaults are [Next_element],
    [Trailing_rejected] and [May_be_empty]. {!section-recovery} follows it
    through a list with a mistake. *)

(** {1 Shared grammar} *)

val path : state -> unit
(** [path st] reads `name` or `m::name`, at the first name. A `::` that no name
    follows, as in `f::<int>(x)`, is left. *)
