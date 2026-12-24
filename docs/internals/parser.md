# Parser

`Parser.parse_file : Token.t list -> Cst.t * Source.Diagnostic.t list` turns the lexer's tokens into a lossless tree and diagnostics. It is pure, takes `.c6` and `.c6i` files alike, and never raises on bad input. `Parser.Stuck` means a bug in the parser.

This document covers what is implemented: types, declarations, blocks, and a small expression parser. Statements other than `return` and expression statements, `sizeof`, `alignof`, macro invocations and `module` are reported as not implemented, each in one named place (see "Not done").

## Layout

- `lib/cst`: the tree. `Green.t` is `{ kind; children }`, a child being a token or a tree. `Node.t` is a green node with its parent. `Dump` prints a tree for tests.
- `lib/parser/machinery` (library `machinery`): the token cursor, events, diagnostics, backtracking, FIRST and recovery sets, `delimited`, `junk`. No grammar except `path`.
- `lib/parser`: the grammar. `Attrs` is a plain module. `Types`, `Expr`, `Decl` and `Stmt` need each other, so each is a functor over the others' signatures (`grammar_intf.ml`), and `parser.ml` ties them with `module rec`.
- `lib/ast`: typed views over CST nodes.

## Events and marks

The grammar does not build trees. It appends events to a list: `Open kind`, `Close`, `Advance` (the next token) and `Attach tree`. `build` replays the list into a green tree.

`open_ st` appends an `Open` and returns a mark, its index. `close st m kind` sets the kind at the mark and appends `Close`. `open_before st m` inserts an `Open` before an earlier mark, which is how a node gets a parent after it is parsed: `a + b` parses `a`, then wraps it.

`nth st k` looks ahead and burns fuel. `advance` consumes a token and refills it. Looking 256 times without consuming raises `Stuck`, so a loop that makes no progress fails at once.

For `int main() { return 0; }` the events build:

```
File
  FnDecl
    Type
      TyBasic 'int'
    'main'
    ParamList '(' ')'
    Block
      '{'
      ReturnStmt
        'return'
        ELit '0'
        ';'
      '}'
```

Every token but `Eof` is in the tree, in order. The parser tests check that.

## Errors and recovery

- `expected st what` reports at the current token and consumes nothing. A second error at the same token is dropped, so a missing piece that several rules notice is reported once.
- A missing closing bracket also points at the bracket it should close (`expect_closing`).
- `junk` wraps the current token and what it starts in an `ErrorTree`. `expect_semi` skips to the next `;` or `}` that is not inside brackets, and stops at a keyword that can only start a declaration or statement.
- `delimited` parses `open elem, elem close`. After an element with no comma it goes on to the next element, except in `<...>` lists, where a missing `>` is more likely and the list ends.
- A node with a missing part still has its kind. A missing expression is an empty `ErrorTree`, so later children keep their place.

## Backtracking

The grammar is context free but not LR(1): the whole type comes before the declared name, so `T[4] buf;` and `xs[4] = 1;` differ only after the brackets.

- `checkpoint st` saves the token position, the length of the event list, the diagnostics and the fuel. `rollback st cp` restores them.
- `attempt st f` runs `f`, which returns an option. If `f` returns `None`, or reports an error, everything it did is rolled back and `attempt` returns `None`. Inside an attempt `error` raises an exception that the attempt catches, so no diagnostic and no event of a failed attempt survives. `lib/parser/machinery/test` tests this.
- `commit st` is called inside an attempt once what was read can be nothing else. From there errors are reported and the attempt goes on. The type parser calls it at a keyword that only a type has (`int`, `const`, `struct`, `typeof`). So `Vec<int v;` reports the missing `>` as a declaration would, instead of failing as an expression.
- `shield st f` runs `f` so that `commit` does not reach the enclosing attempt. The type parser uses it for an array length, which is an expression: a type keyword inside it (in `sizeof(int)`, later) says nothing about whether the statement is a declaration.

### Every use

1. `Decl.try_declaration`: a block item that starts with a name. A declaration is attempted: a whole type, then a name, then `=`, `;` or `,`; or a name, `(` or `<`, a whole parameter list, and `;` or `{`. If that fails the item is an expression statement. Reason: "a statement that can be parsed as a declaration is a declaration" (`SPEC.md` section 3), and nothing before the declared name says which it is. So `T * x;`, `foo(a, b) * c;` and `a < b > c;` are declarations, and `T (x);`, `x = 1;`, `a * b + c;` are expressions. `a * b(c);` declares a function `b`, and `a * b(1);` is an expression, because the parameter list is part of the attempt.
2. `Types.try_type`, used by `Types.type_or_expr`: an operand of `typeof` or `alignas` that starts with a name. A type followed by `)` is attempted. Reason: the operand is a type or an expression and a name starts both.

Nothing else backtracks. A block item or an operand that starts with a token only a type or declaration can start (`int`, `const`, `struct`, `type`, `static`, ...) is parsed directly. At file level everything is a declaration.

## Type or expression

`Types.type_` returns the type's shape:

- `Type_only`: it has a qualifier, a keyword, type arguments, `*`, `?`, `[]`, `[*]` or a named parameter. Nothing but a type.
- `Name_like`: a path, then `[e]` any number of times. Also an expression.
- `Call_like`: as `Name_like` but with `(a, b)` somewhere. A function type, or a call.

`type_or_expr st ~stop` emits a `Type` node for `Type_only`, an expression when no type fits, and for `Name_like` rolls back and emits one `TypeOrExpr` node: a `Path`, then `[e]` groups. The AST gives it as `Operand_either` and name resolution decides. `Call_like` is rejected as not decided: the handoff says `R(P)` is a type, but `sizeof(f(x))` is also C for the size of a call's result.

## Joining `>`

The lexer gives `>` as single tokens with `spacing`. In a type, each `>` closes one argument list, so `Vec<Vec<int>>` needs nothing special. In an expression `Expr.gt_operator` looks at the tokens after a `>`: a joined `>` makes `>>`, a joined `=` makes `>=`, and both make `>>=`. The operator's tokens stay separate children of the `EBinary` or `EAssign` node. `Ast.Expr_binary.op` reads them back as `Shr` or `Ge`. `x > = 1` is an error.

`<` opens type arguments only where a type is expected, and after `::` in an expression (`f::<int, auto>(x)`).

## Types in the CST and the AST

There are no declarators. A `Type` node holds, in source order: qualifier tokens, one specifier node (`TyBasic`, `TyName`, `TyStruct`, `TyEnum`, `TyEnumUnion`, `TyTag`, `TyTypeof`), more qualifier tokens, then suffix nodes (`PointerSuffix`, `OptionalSuffix`, `ArraySuffix`, `FnSuffix`) with qualifier tokens between them.

`char* const*` is:

```
Type
  TyBasic 'char'
  PointerSuffix '*'
  'const'
  PointerSuffix '*'
```

`Ast.Type.structure` turns that into the type, outermost first: `Ty_pointer`, `Ty_optional`, `Ty_array`, `Ty_slice`, `Ty_function`, `Ty_qualified`, `Ty_specifier`. Suffixes apply left to right. A qualifier applies to what is to its left, or to the specifier when it comes first. A run of adjacent bracket suffixes is the exception: it reads in C order, so the first bracket is the outermost array.

| Written | Structure |
|---|---|
| `Node*?` | optional of pointer to `Node` |
| `int[3][4]` | array of 3 of array of 4 of `int` |
| `int[][3]` | slice of array of 3 of `int` |
| `int[3]*[4][5]` | array of 4 of array of 5 of pointer to array of 3 of `int` |
| `void(Event* ev)*[]` | slice of pointer to function |
| `char* const*` | pointer to `const` pointer to `char` |
| `const char[]` | slice of `const char` |

A qualifier after the last bracket of a run applies to the whole run. A qualifier between two brackets (`int[3] const [4]`) is rejected: the spec does not say whether it ends the run.

## Declarations

A declaration is attributes, specifier keywords (`static`, `extern`, `constexpr`, `auto`, `thread_local`, `register`, `inline`, `_Noreturn`, `alignas(...)`), a type, then a name. `name(` or `name<` starts a function (`FnDecl`, with a `Block` when it is a definition). Anything else is a list of variables (`VarDecl`). With `auto` and a name followed by `=`, `;` or `,` there is no type: C23's `auto x = 1;`.

`.c6` and `.c6i` share the grammar: a function with no body, a variable with no initializer and `type N;` all parse, and a later phase says where each is allowed.

C spellings are recognised where that is cheap and reported with the C6 spelling: `char buf[16]`, `int (*f)(int)`, `int *p, *q`, `struct name { ... }`, `struct name`.

## The AST

`'k Ast.node` is a `Cst.Node.t` with a phantom tag. `Ast.category` classifies every CST kind in one exhaustive match, and the casts (`decl`, `specifier`, `suffix`, `expr`, `stmt`) are built on it. Accessors find children by kind and by the tokens around them and return options or lists, so a broken tree gives `None`, never an exception. `Ast.ty` is the one type that is not a view: it is computed from a `Type` node by `Type.structure`.

## Not done

Each is one function to replace:

- `Stmt.unsupported_statement`: `if`, `switch`, loops, `break`, `continue`, `defer`, `fallthrough`, labels.
- `Expr.unsupported_expression`: `sizeof`, `alignof`, macro invocations. `Types.type_or_expr` is the operand parser `sizeof` and macro arguments need. Slicing (`a[i..j]`), compound literals and the errors for `->`, `as` and casts are not there either.
- `Decl.unsupported_declaration`: `module` and macro invocations as declarations.
- The errors that name a replacement for `typedef`, `goto` and `[[fallthrough]]`.
- Attributes after a type or a name (`int x [[a]]`). They are parsed before a declaration, a parameter, a member, a statement and after an enumerator's name.
- Recovery skips to a `;` or `}` without matching brackets first, so a stray `]` or `)` can end a block early.

An expression parsed inside a speculative type must be wrapped in `shield`, as the array length is.
