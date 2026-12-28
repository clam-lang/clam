(** Types: `int`, `const T*?`, `Vec<int>[4]`, [struct { int x; }].

    In C a type is written around the name that it is for: `int ( *f)(int)`. In
    Clam the whole type comes first, `int(int)* f`, and is read from left to
    right. It is one specifier, then any number of suffixes, each of which makes
    a new type of what is before it:

    {v
    int[4]*? p;

    Type
      TyBasic 'int'            int
      ArraySuffix              array of 4 int
        '['
        ELit '4'
        ']'
      PointerSuffix '*'        pointer to that array
      OptionalSuffix '?'       that pointer, or null
    v}

    Brackets next to each other are the exception. They read as in C, so
    `int[3][4]` is 3 arrays of 4 `int`.

    The tree only has the parts, in the order of the source.
    [Ast.Type.structure] makes the nested type from them.

    A qualifier is about what is to its left, or about the specifier if it comes
    first. So `const int*` points to a constant, and in `int* const` the pointer
    is constant.

    {1 C's way of writing it}

    A declarator from C is reported with what to write in its place, and goes
    into an error tree:

    {v
    int buf[16];

    error: C declarator syntax is not supported
    help: write the length in the type, before the name: `int[16] buf`
    v}

    {1 A type or an expression}

    [type_or_expr] reads the operand of `sizeof(T)` and the like, where a name
    can be a type or a variable. {!Grammar_intf.TYPES.type_or_expr} shows what
    the tree has for it. *)

module Make (_ : Grammar_intf.EXPR) (_ : Grammar_intf.DECL) : Grammar_intf.TYPES
