(** Answers a request for the semantic tokens of a whole file with
    {!Semantic.Name_kinds}: what each name stands for, which an editor colours
    it by.

    The protocol has a token as five numbers, and its place from the token
    before it. In this file

    {v
    constexpr int LIMIT = 3;
    int twice(int n) { return n * LIMIT; }
    v}

    the answer is the numbers in the middle, without the names:

    {v
              lines   characters from the
              down    last token, or the    length   type   modifiers
                      start of the line
    LIMIT     0       14                    5        5      3
    twice     1       4                     5        3      1
    n         0       10                    1        4      1
    n         0       12                    1        4      0
    LIMIT     0       4                     5        5      2
    v}

    The type is an index in the types of {!legend}, and the modifiers are a bit
    for each of its modifiers: 1 for `declaration`, 2 for `readonly`, 4 for
    `abstract` and 8 for `defaultLibrary`. *)

val legend : Linol.Lsp.Types.SemanticTokensLegend.t
(** What the numbers of the types and the modifiers mean, which the client is
    told when it starts. *)

val of_file :
  Semantic.Workspace.t -> Document.t -> Linol.Lsp.Types.SemanticTokens.t
(** [of_file workspace doc] is the tokens of the file of [doc]: each name whose
    kind is known, and nothing for a keyword, a literal or a comment, which the
    editor colours by the syntax. A name that is spliced over two lines with a
    backslash is left out, as a token of the protocol is in one line.

    The protocol has no type for a functor, a module type or a constant. A
    functor is a [namespace] as a module is, a module type an [interface], and a
    constant a [variable] that is [readonly]. *)
