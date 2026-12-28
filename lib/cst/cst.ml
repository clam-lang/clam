(** The tree that the parser makes of a file. It holds every token that the
    lexer gave for it, in order, also those that made no sense. Such a tree is
    called a concrete syntax tree, and here also a {e green} tree.

    For `int x = 1;` it is:

    {v
                 File
                  |
               VarDecl
              /   |   \
          Type Variable ';'
            |    /  |  \
      TyBasic  'x' '=' ELit
            |            |
          'int'         '1'
    v}

    The leaves are the tokens. Read from left to right they are the program
    again: `int x = 1 ;`. The spaces and comments between them are not in the
    tree, but each token knows its place in the source. {!Dump} prints the same
    tree as text, with a node's children further in:

    {v
    File
      VarDecl
        Type
          TyBasic 'int'
        Variable
          'x'
          '='
          ELit '1'
        ';'
    v}

    {1 Going up}

    A green tree only goes down: a [Variable] does not know which declaration it
    is in. {!Node} adds that. A {!Node.t} is a tree together with the way that
    led to it from the root:

    {v
    green tree                 nodes, as someone goes down

    File           <---------  root file
      |                          ^
      | child 0                  | parent
      v                          |
    VarDecl        <---------  { parent; index = 0 }
      |                          ^
      | child 1                  | parent
      v                          |
    Variable       <---------  { parent; index = 1 }
    v}

    The green tree is made once, by the parser. Nodes are made when they are
    asked for and cost little, as each only points at its green tree and its
    parent.

    {1 Who uses it}

    The parser makes it. The library [ast] reads it: [Ast] gives a [VarDecl]
    node as a variable declaration with a type and names. The later phases use
    that, and seldom look at the kinds here. *)

include Green

module Node = Node
(** A place in the tree, from which its parent can be reached. *)

module Dump = Dump
(** A tree as text, for tests. *)

module Tokens = Tokens
(** The tokens of a tree. *)
