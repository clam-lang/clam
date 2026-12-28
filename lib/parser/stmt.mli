(** Statements, and the blocks that hold them.

    {1 What an item of a block is}

    A keyword shows at once what it starts: `return` a statement, `int` a
    declaration. A name can start three things:

    {v
    outer: while (b) { }     a label: a `:` follows the name
    T * x;                   a declaration, by [Lookahead.begins_declaration]
    f(x);                    an expression statement: anything else
    v}

    {1 Conditions}

    What is in the parentheses of `if`, `switch` and `while` can be a condition,
    a declaration, or both. All three are a [CondHeader]:

    {v
    if (n > 0) ...                   '(' EBinary ')'
    if (int n = next()) ...          '(' VarDecl ')'
    if (int n = next(); n > 0) ...   '(' VarDecl EBinary ')'
    v}

    In the last one the `;` belongs to the [VarDecl].

    {1 Switches}

    The labels and the statements of a `switch` are grouped, so that later
    phases need not look for where a case ends. In C they are a flat list:

    {v
    switch (n) {             SwitchStmt
        case 1:                CaseClause
        case 2:                  CaseLabel    case 1:
            break outer;         CaseLabel    case 2:
        default:                 BreakStmt    break outer;
            break;             CaseClause
    }                            CaseLabel    default:
                                 BreakStmt    break;
    v}

    `case` and `default` are read only directly inside the braces of a `switch`.
    Anywhere else they are reported. *)

module Make (_ : Grammar_intf.EXPR) (_ : Grammar_intf.DECL) : Grammar_intf.STMT
