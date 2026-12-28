(** The syntax tree as the later phases read it: a view for each kind of node,
    with functions that find its parts by name.

    The parser builds a [Cst.t], which has every token of the source, and in
    which all nodes have one type. [Ast] adds what is known of each kind: that a
    [ReturnStmt] may have a value, and that an [EBinary] has a left side, an
    operator and a right side. Name resolution and the type checker go through a
    program with these functions.

    {1 A program and its views}

    {v
    int add(int a, int b) {
        return a + b;
    }
    v}

    On the left is the tree that the parser makes of it. On the right is the
    function that gives each part:

    {v
    File
      FnDecl                    File.decls: one, as a Decl_fn
        Type                    Fn_decl.result
          TyBasic 'int'
        'add'                   Fn_decl.name
        ParamList               Fn_decl.params: two
          '('
          Param
            Type                Param.ty
              TyBasic 'int'
            'a'                 Param.name
          ','
          Param
            Type
              TyBasic 'int'
            'b'
          ')'
        Block                   Fn_decl.body
          '{'
          ReturnStmt            Block.stmts: one, as a Stmt_return
            'return'
            EBinary             Return_stmt.value: an Expr_binary
              EPath             Expr_binary.lhs: an Expr_path
                Path 'a'        Expr_path.path
              '+'               Expr_binary.op: Arithmetic Add
              EPath             Expr_binary.rhs: an Expr_path
                Path 'b'
            ';'
          '}'
    v}

    A view is the node itself and not a copy of it. Only its type is new: an
    [expr_binary] is a [Cst.Node.t] of the kind [EBinary]. {!syntax} gives the
    node back, and {!span} the part of the source that it covers.

    Where nodes of several kinds can be, the result is a variant with a view in
    each constructor, such as {!decl}, {!stmt} or {!expr}. This gives the value
    that a statement returns, if it is a `return` with one:

    {[
    let returned_value = function
      | Stmt_return s -> Return_stmt.value s
      | _ -> None
    ]}

    {1 A program with a mistake}

    The parser makes a tree of any text, so a part can be missing. No function
    here raises for that. This is the `return` above without its `b`:

    {v
    return a + ;

    ReturnStmt
      'return'
      EBinary
        EPath                   Expr_binary.lhs: an Expr_path, as before
          Path 'a'
        '+'                     Expr_binary.op: Arithmetic Add, as before
        ErrorTree               Expr_binary.rhs: Some (Expr_error _)
      ';'
    v}

    The parser puts an `ErrorTree` where an expression is missing, so what is
    beside it keeps its place. A missing name leaves nothing behind, and is
    [None]:

    {v
    return p.;

    ReturnStmt
      'return'
      EMember
        EPath                   Expr_member.base: an Expr_path
          Path 'p'
        '.'
                                Expr_member.name: None
      ';'
    v}

    [None] is also what a part gives that is allowed to be left out, such as the
    value of `return;`. A phase that gets [None] for a part that must be there,
    or an [Expr_error], a [Decl_error] or the like, says nothing: the parser has
    reported it.

    {1 Types}

    A type is a flat row in the tree, and its structure depends on the order of
    what is in it. {!Type.structure} works that out and gives a {!ty}, which is
    computed and is not a view.

    {1 A type or an expression}

    In `sizeof(x)` the parser cannot tell whether `x` is a type or a variable.
    Such an operand is a {!type_or_expr}, which can be read as either one, and
    name resolution decides. *)

include Ast_intf.S
