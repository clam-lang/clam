(** The comment that tells [clam-fmt] to leave a file as it is written:

    {v
    // clam-fmt: off, as a line that ends in a backslash is tested here
    long line = 1 + \
        2;
    v}

    It is for the whole file, so it has to be before the first token. What is
    after `off` is for the reader. *)

(** [Off] is for a file that has the comment. *)
type t = On | Off

val read : string -> Lexer.result -> (t, Source.Diagnostic.t list) result
(** [read source lexed] is what the comments of [source] say, from which [lexed]
    was made. A comment that starts with `clam-fmt:` and does nothing is an
    error:

    {v
    // clam-fmt: of          unknown `clam-fmt` comment
    int x;
    // clam-fmt: off         `clam-fmt: off` after the start of the file
    v} *)
