(** Declarations: of variables, functions and types, in a file, a module or a
    block.

    {1 Which kind it is}

    The first token after the attributes decides, or else what follows the type:

    {v
    [[a]];                         AttrDecl, attributes and nothing else
    type N = int;                  TypeDef
    static_assert(e, "text");      StaticAssert
    #name(a, b);                   MacroDecl
    module ..., using ...          left to [Modules]

    static int  f  ( int a ) { }
    ----------  |  |
    specifiers  |  +-- `(` or `<` after the name:  FnDecl
    and a type  name
                   anything else:                  VarDecl
    v}

    In a block, whether a name starts a declaration at all is decided before, by
    [Lookahead]. At the level of a file everything is a declaration.

    {1 A function that lost a brace}

    A missing [{] would make every line after it an error of its own. So how the
    lines are indented is looked at. This function lost its [{]:

    {v
    int f(int a)
        a += 1;
        return a;
    }

    error: expected `;` or a function body, found `a`
    v}

    The lines are further to the right than `int`, so they are read as the body,
    through the [}]. The tree is that of a function whose [Block] has no [{],
    and there is one message. *)

module Make
    (_ : Grammar_intf.TYPES)
    (_ : Grammar_intf.EXPR)
    (_ : Grammar_intf.STMT)
    (_ : Grammar_intf.MODULES) : Grammar_intf.DECL
