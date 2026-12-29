(** The comments and empty lines of a file, by the token that they belong to.
    They are not in the tree, so [Layout] asks here when it prints a token.

    {1 Which token a comment belongs to}

    {v
    // Counts the words.          before size_t, on its own line
    size_t count(
        char[] text, // UTF-8     after the comma
        /* unused */ int flags    before int
    );
    v}

    A comment that is the last thing on the line of a token belongs to that
    token. Any other belongs to the token after it, which can be the end of the
    file. *)

type comment = {
  text : string;
  starts_line : bool;  (** no token and no comment is before it on its line *)
  ends_line : bool;  (** nothing is after it on its line *)
  after_blank_line : bool;
}

type around = {
  before : comment list;
  after : comment list;  (** all on the line of the token *)
  blank_line_before : bool;
      (** an empty line is before the token, and before its first comment if it
          has any in [before] *)
  blank_line_after_comments : bool;
      (** an empty line is between the last comment of [before] and the token *)
  previous : Token.t option;  (** the token before this one *)
}

type t

val make : string -> Lexer.result -> t
(** [make source lexed] is the comments of [source], from which [lexed] was
    made. *)

val around : t -> Token.t -> around
(** [around t token] is what is around [token], one of the tokens that [t] was
    made from. It raises [Not_found] for any other. *)
