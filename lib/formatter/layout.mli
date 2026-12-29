(** How each construct of Clam is laid out: from the tree of a file to a {!Doc},
    which {!Formatter} prints.

    {1 The rules}

    Most nodes are their parts in a row. What is in brackets is a group, which
    is on one line if it fits and has one item on each line otherwise. With a
    width of 40:

    {v
    stdio::fprintf(
        stdio::stderr,
        c"error: %s\n",
        message
    );
    v}

    These are the cases with a rule of their own:

    {v
    a list that ends in a comma         one item on each line, also if it fits
    a chain of one level, a + b - c     a group, with each operator first on
                                        its line
    a block, a module, an enum union    always broken, unless it is empty
    a function of one simple statement  a group: int one() { return 1; }
    a module type of one declaration    a group
    if (x) return;                      a group, if there is no else, and so
                                        are while and for
    case 1: case 2: return x;           a group, if there is one statement
    v}

    A simple statement is one with no statement in it: a call, an assignment, a
    [return], a [break], a [continue] or a lone [;].

    Only the tokens and the comments decide, and not where the lines of the
    source end. A comment goes with the token whose line it ends, as {!Trivia}
    says. The other exception is an empty line between two items of a file, a
    block or a list in braces. One is kept, and more become one. Braces that fit
    on one line have none. *)

val file : source:string -> Trivia.t -> Cst.t -> eof:Token.t -> Doc.t
(** [file ~source trivia tree ~eof] is the layout of [tree], a whole file with
    no error in it, whose text is [source]. [eof] is its last token, which is
    not in the tree and can have comments before it. It raises
    [Invalid_argument] if there is an error in the tree. *)
