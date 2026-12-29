(** From the tokens of a file to its tree, and to messages about what is wrong.

    {v
    source          int sum = a + ;
      |
      | Lexer
      v
    tokens          int  sum  =  a  +  ;  and the end of the file
      |
      | Parser
      v
    tree            VarDecl, with an empty ErrorTree after the `+`
    messages        expected an expression, found `;`
    v}

    There is always a tree, however wrong the program is, so an editor can still
    work with the rest of the file. For `int sum = a + ;` it is:

    {v
    File
      VarDecl
        Type
          TyBasic 'int'
        Variable
          'sum'
          '='
          EBinary
            EPath
              Path 'a'
            '+'
            ErrorTree
        ';'
    v}

    The parser looks at nothing but the tokens of the one file. It does not know
    what a name stands for, and where that matters the tree says so: the `T` of
    `sizeof(T)` is a [TypeOrExpr], and name resolution decides.

    {1 Reading the code}

    + [Machinery] is what the grammar is written with: tokens, tree, errors.
    + [Lookahead] tells a declaration from an expression.
    + [Grammar_intf] lists the parts of the grammar and what each reads.
    + [Decl], [Types], [Stmt], [Expr] and [Modules] are those parts.
    + [Attrs], [Directive] and [Unnamed_application] are small things that they
      share. *)

exception Stuck of string
(** The parser stopped making progress: a bug in the parser, whatever the input.
*)

val parse_file : Token.t list -> Cst.t * Source.Diagnostic.t list
(** [parse_file tokens] is the tree of a [.clm] or [.clmi] file, and what is
    wrong in it, in the order that it was found. The tree holds every one of
    [tokens] but the end-of-file token, which must be the last. *)
