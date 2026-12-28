(** Turns the text of a file into tokens, which is the first step of the
    compiler. The parser reads its result.

    {1 An example}

    For the line `Vec<Vec<int>> v; // two` the result is:

    {v
    span      spacing    text
    0..3      Spaced     Vec
    3..4      Joined     <
    4..7      Joined     Vec
    7..8      Joined     <
    8..11     Joined     int
    11..12    Joined     >
    12..13    Joined     >         two tokens, and not one >> as in C
    14..15    Spaced     v
    15..16    Joined     ;
    23..23    Spaced     EOF
    v}

    with one comment, [17..23]. [Joined] says that a token starts right where
    the one before it ends. The parser needs it to know `a >> b` from `a > > b`.

    {1 The steps}

    {v
         the source text
                |
         Splice.remove        a backslash and a newline are taken out
                |
         Scan.trivia          skips white space, and notes the comments
         Scan.token           finds one token, with its span
                |
         back to the source   each span is moved to where the text was, and
                |             gets its line and column
             result
    v} *)

type result = {
  tokens : Token.t list;  (** in order; the last one is [Eof] *)
  diagnostics : Source.Diagnostic.t list;
  comments : Source.Span.t list;
      (** in order; the lexer skips them, so they aren't tokens *)
}

val run : string -> result
(** [run source] is the tokens of [source]. It never raises.

    A mistake is in [diagnostics], and there is still a token where the lexer
    can make one, so that the parser doesn't report the same mistake again.
    `1_000` is an error and an [Int_const "1_000"], and a string with no closing
    quote is a [String] to the end of its line. A character that starts no token
    is reported and left out. *)
