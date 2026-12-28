(** Joins the lines that a backslash at the end of a line splits, before the
    lexer looks for tokens, and remembers where everything was. This is C23's
    translation phase 2.

    It has to come first, as the backslash can be anywhere, also inside a word:

    {v
    source       i n t   t o \ $ t a l   =   1 ;       $ is the newline
    offset       0 1 2 3 4 5 6 7 8 9 ...

    text         i n t   t o t a l   =   1 ;
    offset       0 1 2 3 4 5 6 7 8 ...
    v}

    The lexer finds the token `total` at [4..9] of the text. In the source it is
    at [4..11], with the backslash and the newline in it, and {!span} says so.
*)

type t

val remove : string -> t
(** [remove source] takes out each backslash that is directly before a newline,
    with the newline. That can be `\n` or `\r\n`. *)

val text : t -> string
(** [text t] is the source without its splices. *)

val span : t -> Source.Span.t -> Source.Span.t
(** [span t span] is the span of the source that [span], a span of [text t],
    came from. A splice inside it is a part of the result, and one before or
    after it is not. *)
