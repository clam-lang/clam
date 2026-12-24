# Parser

`Parser.parse_file : Token.t list -> Cst.t * Source.Diagnostic.t list` turns the lexer's tokens into a lossless tree and diagnostics. It is pure, takes `.c6` and `.c6i` files alike, and never raises on bad input. `Parser.Stuck` means a bug in the parser.

This document covers types, declarations, modules, statements, expressions and macro invocations.

## Layout

- `lib/stdx`: the project's additions to the standard modules (`List.fold`, `Option.and_then`, `String.take`, `String.drop`, `String.slice`, `Sys.args`), opened in every library by its `dune` file.
- `lib/cst`: the tree. `Green.t` is `{ kind; children }`, a child being a token or a tree. `Node.t` is a green node with its parent. `Dump` prints a tree for tests, `Tokens.of_tree` gives a tree's tokens in order, and `Tokens.lossless` says whether a tree holds every token it was parsed from.
- `lib/parser/machinery` (library `machinery`): the token cursor, events, diagnostics, backtracking, FIRST and recovery sets, `delimited`, `junk`. No grammar except `path`.
- `lib/parser`: the grammar. `Attrs`, `Directive` and `Undecided` are plain modules. `Types`, `Expr`, `Decl`, `Stmt` and `Modules` need each other, so each is a functor over the others' signatures (`grammar_intf.ml`), and `parser.ml` ties them with `module rec`.
- `lib/ast`: typed views over CST nodes.

## Events and marks

The grammar does not build trees. It appends events to a list: `Open kind`, `Close`, `Advance` (the next token) and `Splice` (nodes built earlier, see "Memoising"). `build` replays the list into a green tree.

`open_ st` appends an `Open` with no kind and returns a mark, its index. `close st m kind` sets the kind at the mark and appends `Close`. A node that is never closed has no kind, and building it raises. `open_before st m` opens a node before an earlier mark, which is how a node gets a parent after it is parsed: `a + b` parses `a`, then wraps it. No event moves for it: a `Wrap` event is appended, and the event at the mark records that the `Wrap` opens just before it (`state.wrappers`). `build` opens an event's wrappers before the event, the last one first, and passes over the `Wrap` where it lies. So a chain of binary operators costs time linear in its length. A wrapper lost to a rollback is told from one that is there by the event it names (`Machinery.wrapper`).

`nth st k` looks ahead and burns fuel. `advance` consumes a token and refills it. Looking 256 times without consuming raises `Stuck`, so a loop that makes no progress fails at once. Leaving a level of nesting (see "Nesting") for the first time since a token was consumed refills it too: a deep nest that ends in an error looks at the same token at every level on the way out, and a loop cannot leave the same level twice.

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

- `expected st what` reports at the current token and consumes nothing. Each error is about a token or a range of tokens (`Machinery.reported`), and a second error about the same one is dropped, so a missing piece that several rules notice is reported once. A `;` missing at the end of a line is about the token found on the next line and is shown at the end of the line, so it is dropped after another error at that token, and no step asks what has been reported.
- A node with a missing part still has its kind. A missing expression is an empty `ErrorTree`, so later children keep their place. No postfix operator is applied to a missing operand.

Recovery never changes how correct text is parsed. Once an error has been reported it may use the layout: which line a token is on, and how far it is indented. The rules, each in one helper of `Machinery` unless said otherwise:

- Skipping matches brackets by kind (`skip_to`, `skip_group`). A closing bracket closes the nearest bracket of its kind that was skipped, and the ones left open inside it are given up. A keyword that starts a declaration or statement ends an open parenthesis.
- `expect_semi`: a `;` missing before a token that starts a line is reported at the end of the line before, and nothing is skipped, so the next line is parsed as written. Otherwise what is in the way is skipped with `skip_to_end`: to a `;` or `}`, a keyword that starts a declaration or statement, or the end of the line. Nothing is skipped at the `)` or `]` of a bracket that the statement is inside (`at_enclosing_closer`), so `if (int x = 1, y)` is one error and its `)` is still read.
- `at_stray_brace`: while skipping, a `}` in the middle of a line whose `{` is on an earlier line is skipped too. It is more likely a slip than the end of the block.
- `expect_closing`: a missing `)`, `]` or `}` also points at the bracket it should close. When the closing bracket is further on in the line, what is in the way is skipped up to it (`further_on_line`), so `f(a; b)` is one error.
- `delimited` parses `open elem, elem close`. After an element with no comma, or something that is no element, it skips to the next comma or the closing bracket when one is further on in the line (`skip_to_comma`), and otherwise ends the list. When there is neither, the rest of the line is skipped with it (`skip_rest_of_line`). A closing bracket of another kind that closes nothing around it is skipped (`at_stray_closer`). In `<...>` lists a missing `>` is more likely, and the list ends at once. A comma before the closing bracket is reported, as what the list holds is expected after it (`element_after_comma`, which the parameter list uses too), unless the caller allows it, as enumerator lists and braced initializers do, following C23.
- `junk` wraps a token that starts nothing in an `ErrorTree`, with the rest of its line or its brackets.
- `Decl.declaration_list`: a run of tokens that start no declaration is reported once. A statement there is taken to be the rest of a function that lost its header or its `{`: it is read as block items for as long as they are indented past the declarations around them, then its `}` (`Stmt.lost_statements`).
- `Decl.function_end`: after a function header with no `;` and no `{`, a statement keyword or a line indented past the function is read as the body, through its `}`.
- No clause of a `for` header starts with `{`, so a header that lost its `)` does not take the body for a clause.
- A `switch` or a module switch with no `{` still reads its cases. A `case` that is not directly in a `switch` is reported once and read with the clauses after it.
- A struct's member list ends at a keyword that starts a declaration or statement (but a storage class such as `static` that is on the line of the member before it, or starts a line no further left than the first member, is reported as a storage class on a member, which is then read), and a module switch's cases at one that starts a declaration and a line: the `}` is taken to be missing.
- A declared variable with no name does not read an initializer. In a block, what can only be a type and is followed by `=`, `;` or `,` is a declaration with its name left out only when it is no expression either (use 1 under "Backtracking").

`test/fuzz/fuzz.exe` is how these were found: it parses every file it is given cut short at each token, and with each token left out, written twice, or swapped with the next, renders every diagnostic, and with `--cascades N` prints the changes that add N or more diagnostics. It is not part of `dune runtest`.

`Report.render` gives a related span that touches the primary one as a note: Grace fails an assertion when asked to draw two labels with nothing between them, as for `g(;`.

## Backtracking

The grammar is context free but not LR(1): the whole type comes before the declared name, so `T[4] buf;` and `xs[4] = 1;` differ only after the brackets.

- `checkpoint st` saves everything a parser changes as it reads: the token position, the length of the event list, the diagnostics, the fuel, the level of nesting the fuel was last refilled at (`floor`), and whether nesting too deep has been reported. `rollback st cp` restores them. The depth of nesting is not saved: `nested` restores it itself.
- `attempt_at st f` is `attempt` that also says which token a failed attempt had reached (`Stopped_at`), for choosing between two readings that both fail. `reporting st` says whether `commit` was reached.
- `attempt st f` runs `f`, which returns an option. If `f` returns `None`, or reports an error, everything it did is rolled back and `attempt` returns `None`. Inside an attempt `error` raises an exception that the attempt catches, so no diagnostic and no event of a failed attempt survives. `lib/parser/machinery/test` tests this.
- `commit st` is called inside an attempt once what was read can be nothing else. From there an error does what it did outside the attempt: it is reported and the attempt goes on, or, when the attempt is inside another attempt or a shield, it still ends the attempt. So nothing is ever reported inside a speculation, and `memoised` can keep whatever it read without an error. The type parser calls it at a keyword that only a type has (`int`, `const`, `struct`, `typeof`). So `Vec<int v;` reports the missing `>` as a declaration would, instead of failing as an expression.
- `shield st f` runs `f` so that `commit` does not reach the enclosing attempt. `memoised` uses it for the expression between brackets: a type keyword inside an array length (in `sizeof(int)`) says nothing about whether the statement is a declaration.

### Every use

1. `Decl.try_declaration`: a block item that starts with a name. A declaration is attempted in two steps. First a whole type and then a declared name: a name before `=`, `;` or `,`, or a name, `(` or `<`, a whole parameter list, and `;` or `{`. If that fails the item is an expression statement. Then the rest of the declaration, to its `;` (`Decl.completed`): `a ? b = c : d;` starts as a declaration of `b` with the type `a?` would, and only the `:` shows it is none. So the whole declaration is read inside the attempt, and an error anywhere in it leaves it incomplete, unless `commit` was reached, when it is a declaration and its errors are reported. An incomplete declaration is rolled back and the item is attempted as an expression statement. If that parses, it stays. If neither parses, the reading that got further is read again for its errors, and the declaration when both got as far (`Decl.other_reading`): `T x = 1 2;` is reported as a declaration, and `a ? b = c : d` with no `;` as an expression. A type that can only be a type and has `=`, `;` or `,` after it (`Vec<T>[] = e;`) counts as a declaration with its name left out, which is always incomplete, so it is one only when the expression fails too. A statement is read at most three times, and no statement is inside another's attempt, since an initializer holds no statements and a function body in a block is an error before it is read. Reason: "a statement that can be parsed as a declaration is a declaration" (`SPEC.md` section 3), and nothing before the declared name says which it is. So `T * x;`, `foo(a, b) * c;` and `a < b > c;` are declarations, and `T (x);`, `x = 1;`, `a * b + c;` are expressions. `a * b(c);` declares a function `b`, and `a * b(1);` is an expression, because the parameter list is part of the attempt.
2. `Types.try_type`, used by `Types.type_or_expr`: an operand of `typeof`, `alignas`, `sizeof` or `alignof` that starts with a name. A type followed by `)` is attempted. Reason: the operand is a type or an expression and a name starts both. When the type could also be an expression, it is rolled back and read again as a `TypeOrExpr`.
3. `Expr.paren_name`: `(` then a name, where an expression is expected. A type followed by `)` is attempted with `try_type`. Reason: `(T){ 1 }` and `(Vec<int>){}` are compound literals and `(x)` is an expression, and only what is after the `)` says which. If the type is not also an expression (`(T*)`), it stays. If it is (`(T)`, `(T[2])`, `(f(x))`), it is rolled back and read as a `TypeOrExpr` before `{` or before what only a C cast could have after it, and as an expression otherwise.
4. `Expr.sizeof_parenthesised`: `sizeof (`. The parenthesised operand is read with `type_or_expr`. If a postfix operator or `{` follows, the parentheses were only the start of the operand (`sizeof (x)[0]`, `sizeof (T){ 0 }.m`). Reason: C23 gives `sizeof unary-expression` and `sizeof ( type-name )`, and they differ only after the `)`. A type before `{` and an expression are wrapped where they are, as an `ECompound` or an `EParen`, with `open_before`. Only a `TypeOrExpr` before a postfix operator is rolled back and read again, as a parenthesised expression.
5. `Decl.header_declaration`: what follows the `(` of `if`, `switch` and `while` when it starts with a name. The attempt is the one of use 1, and the declaration must reach its `;` or the `)` of the header. Reason: the same rule applies in a condition, so `if (a * b)` and `if (a ? b = c : d)` are expressions and `if (T* p = f())` is a declaration. What reads as a function declaration is not taken here, so `if (x g();` reports its missing `)`. When nothing is declared, nothing is left behind and the caller reads the condition.
6. `Stmt.attributes_then_label`: `[[` directly inside a `switch`. The attributes are read and rolled back with `checkpoint` and `rollback`, not in an attempt, to see whether `case` or `default` follows. Reason: attributes come before a label and before a statement, and a label ends the case clause before it while a statement goes into it. What is wrong with the attributes is reported when they are read for good.

Nothing else backtracks. A block item or an operand that starts with a token only a type or declaration can start (`int`, `const`, `struct`, `type`, `static`, ...) is parsed directly. At file level everything is a declaration.

### Memoising

Uses 1 to 5 read a type and then read the same tokens again as an expression or a `TypeOrExpr`. A type reaches an expression through its brackets (`T[n]`), and that expression can hold parentheses that start the same thing over, so without care `(a[(a[(a[0])])])` is read twice at every level: time exponential in the depth.

`memoised st rule f` is around every expression between square brackets: an array length (`Types.array_suffix`), the index of a `TypeOrExpr` (`Types.neutral_index`), both with the rule `Bracketed_expr`, and an index or the first bound of a slice (`Expr.index_or_bound`, `Index_or_bound`). The two rules differ in what `..` after the expression means, so they are kept apart: each has its own table, keyed by token position.

- Inside an attempt, `f` runs shielded, and what it did is remembered for its rule and token position. If it reported nothing, its events are built into nodes at once and replaced by one `Splice` event, so an enclosing memoised expression does not copy them again. If it raised, it is remembered as failing.
- Asked again for the same rule at the same position, the nodes are spliced in and the tokens skipped. A remembered failure ends an attempt at once. Outside an attempt a failure is run again, so that its errors are reported.
- Outside an attempt nothing is remembered: that reading is not repeated.

So each bracketed expression is parsed at most once per rule during attempts and once for good. `lib/parser/test/nesting_test.ml` parses 200 levels of each nested form. `test/fuzz/fuzz.exe --digest` prints a digest of every tree and diagnostic over the changed inputs, which is how it was checked that memoising changes no result.

### Nesting

`nested st ~too_deep f` counts levels: it is around `Expr.unary`, the right operand of an assignment, the middle and right operands of `?:`, `Types.type_`, `Types.neutral`, `Stmt.block_item`, `Decl.declaration` and `Modules.module_expr`, the rules that contain themselves. Past 4096 levels it reports "nesting must not be more than 4096 levels deep" and runs `too_deep`, which skips what is there (`skip_element`, or `stray` for a statement or declaration). It is reported once until the level above the deepest is left, since the operands beside the one that was too deep are as deep. The skip ends at a `:` that no skipped `?` is waiting for, so the `?:` around it still finds its `:`. An `else if` chain counts a level for each `if`, since the tree nests that way.

OCaml 5 grows the stack on the heap, and three million nested parentheses parsed without overflowing before the limit was added. The limit is there so that this does not depend on the stack's size, and so that later phases get a tree of bounded depth.

## Type or expression

`Types.type_` returns the type's shape:

- `Type_only`: it has a qualifier, a keyword, type arguments, `*`, `?`, `[]`, `[*]` or a named parameter. Nothing but a type.
- `Name_like`: a path, then `[e]` any number of times. Also an expression.
- `Call_like`: as `Name_like` but with `(a, b)` somewhere. A function type, or a call.

`type_or_expr st ~stop` emits a `Type` node for `Type_only` and an expression when no type fits. For `Name_like` and `Call_like` it rolls back and emits one `TypeOrExpr` node: a `Path`, then `NeutralIndex` (`[e]`) and `NeutralArgs` (`(a, b)`) groups, where each argument is again a `TypeOrExpr`. So `sizeof(f(x, y[2]))` is:

```
ESizeof
  'sizeof'
  '('
  TypeOrExpr
    Path 'f'
    NeutralArgs
      '('
      TypeOrExpr
        Path 'x'
      ','
      TypeOrExpr
        Path 'y'
        NeutralIndex '[' ELit ']'
      ')'
  ')'
```

The AST gives it as `Operand_either`. `Type_or_expr.as_type` reads it as a type (a function that takes an `x` and a `y[2]` and returns an `f`) and `Type_or_expr.as_expr` as an expression (a call), and name resolution picks one. Anything only a type has (`f(int)`, `f(T x)`, `f(T*)`) makes the operand a `Type`; anything only an expression has (`f(1)`, `f(a + 1)`) makes it an expression.

This is a judgement call to confirm with the language owner. The spec says the operand "is parsed as either a type or an expression, and which it is is settled when its names are resolved", and the handoff lists `R(P)` among the forms that are only types. Carrying both readings follows `AGENTS.md`.

Where both fit, the type is tried first, so a macro argument or operand `a < b > (c)` is the type `a<b>(c)`.

## Expressions

`Expr` is a precedence climber over C23's levels, without the cast level. `E.expr` is an assignment-expression.

- `sizeof` takes a unary expression or a parenthesised `type_or_expr` (`ESizeof`). A comma after an expression operand, `sizeof(a, b)`, is reported as the comma operator. `alignof` takes a parenthesised `type_or_expr`, and an operand that can only be an expression is an error, as C23 gives `alignof` a type.
- `xs[i]` is `EIndex` and `xs[a..b]` is `ESlice`, with either bound missing. `..` anywhere else is reported by `Expr.whole`, which every expression that is not an operand of another goes through.
- A compound literal is `ECompound`: `(`, a `Type` or `TypeOrExpr`, `)`, then an `EBraced`. A parenthesised type that is only a type and has no `{` after it is an error.
- A braced initializer is a primary expression, so it parses wherever an expression does. Whether its type is known there is checked later.
- A run of adjacent string literals with one prefix is one `ELit`. A run with different prefixes is reported as not decided.
- `E.expression` is C23's expression, used where a comma would be the comma operator: an expression statement, `return`, parentheses, an index, a condition, a `for` clause, a `case` label. A comma there is reported as not supported yet.

### C spellings

Each is reported with what to write, and read far enough that the next mistake is still found:

- `p->x` is read as `p.x`, with the `->` left in the `EField`, so `Expr_field.access` is `None`.
- `x as T` is read as an operand, `as` and a type, in an error tree. The message spells the conversion with what was written, `#as(T, x)`, as the one for a cast does (`Expr.conversion_macro`).
- A cast is `(`, a type, `)` and then an operand. After a type that is only a type (`(int)x`, `(T*)p`) anything that starts an expression is the operand. After a type that could be an expression (`(T)`), only what cannot go on from an operand makes it a cast: a name, a literal, `!`, `~`, `sizeof`, `alignof`, a macro. So `(T)x` and `(T)1` are casts, and `(x)(y)`, `(a) - b` and `(a) * b` keep their C meaning as expressions: a call, a subtraction, a multiplication. `(T)-1` and `(T)(x)` are therefore not reported here.
- `f<int>(x)`: `<` then a keyword that only a type starts with is reported as type arguments with no `::`. With a named type, `f<T>(x)` is two comparisons.
- `typedef`, at file level and in a block, is skipped to its `;`. When it is a plain type and a name on one line, the note gives the `type` definition to write.
- `_Generic` is reported as not supported yet.

## Statements

`Stmt.block_item` reads attributes, then a declaration or a statement. A name starts a label when `:` follows it, and otherwise goes through `Decl.try_declaration`. `Stmt.statement` is the body of `if`, `else`, a loop, `defer` or a label: it is a block item, and a declaration there is reported, as C23 does not allow one without a block.

- `if`, `switch`, `while` and `do` hold a `CondHeader`: the parentheses, with a declaration, a condition, or both (C2y's selection header). `if (int n = f(); n > 0)` has a `VarDecl` ending in `;` and then an expression. `if (T*? p = g())` has only a `VarDecl`, with no `;`; it declares one variable, which must have an initializer. `while` and `do` read the same header and report a declaration in it.
- `for` holds a `ForHeader`: the first clause is always a node (a declaration, an `ExprStmt` or an `EmptyStmt`, each with its `;`), then the condition, `;` and the step.
- `switch` holds `CaseClause`s directly in its braces. A clause is one or more `CaseLabel`s and then the block items they share. A label is attributes, then `case expression :` or `default :`. `case rect(*r):` is a call with a dereferenced argument as far as the parser goes. A `case` or `default` reached as a block item is somewhere else, and is reported. A block item before the first label is reported once.
- A `LabeledStmt` is `name :` and a loop or a `switch`. A label on anything else is reported and what follows is read as a block item.
- `break` and `continue` take an optional label. `defer` takes a statement. `fallthrough;` is `FallthroughStmt`.
- `goto` and an `else` with no `if` are reported, each with what to write. `fallthrough` as the name of an attribute is reported by `Attrs.attribute_name`, the one place an attribute's name is read, so it is the same error before a statement, before a label, in a list of attributes and on a declaration.

```
switch (s) { case 1: case 2: g(); default: }
```

is:

```
SwitchStmt
  'switch'
  CondHeader '(' EPath ')'
  '{'
  CaseClause
    CaseLabel 'case' ELit ':'
    CaseLabel 'case' ELit ':'
    ExprStmt
  CaseClause
    CaseLabel 'default' ':'
  '}'
```

## Macro invocations

An invocation is `EMacro`: the `#name` token, then nothing, an `ELit` (a string, or a run of them), or `MacroArgs`. A string literal or a `(` after the name always belongs to it. Each argument is read with `type_or_expr`, so it is a `Type`, an expression or a `TypeOrExpr`. `#as(int, x)` is:

```
EMacro
  '#as'
  MacroArgs
    '('
    Type
      TyBasic 'int'
    ','
    TypeOrExpr
      Path 'x'
    ')'
```

- In an expression it is a primary expression, so `#embed("a")[0]` indexes it.
- At the start of a statement it starts an expression statement, which ends in `;`.
- At file level it is a `MacroDecl`: the invocation, then `;`. A missing `;` is reported at the end of the invocation, with the rule that a macro invocation used as a declaration must end with `;`.

The `;` is a judgement call to confirm with the language owner. The spec says an invocation may appear wherever the kind of syntax it expands to may appear, and shows none as a statement or a declaration. Requiring `;` keeps the parse independent of which macro is named: `#f(x);` is the same tree whether `#f` expands to a statement or to an expression. Without it, `#f (x).y;` would depend on what `#f` is.

The parser does not know the built-in macros. `Directive` is the one place a macro's name is looked at: `#define`, `#undef`, `#if`, `#ifdef`, `#ifndef`, `#elif`, `#elifdef`, `#elifndef`, `#else`, `#endif` and `#pragma` are reported with what replaces them, wherever a macro can appear and also among a struct's members.

- A directive has no terminator. Where a declaration, a statement or a member starts, the rest of its line is skipped, using the tokens' `line`. Inside an expression the skip also stops before a `;`. A directive continued with a backslash is skipped only to the end of its first line.
- `#line` is a macro. It is reported as C's directive only when a number follows it, which no expression allows. `#line "f.c"` is a valid invocation form and is left to the phase that knows `#line` takes no argument.
- `#name <` at file level is reported as a C header name, since a file is named by a string literal, and the line is skipped.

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

A `Member` of a `struct`, `union` or `enum union` body is a type and then `Field`s, each a name, a name and a bit-field width, or a width alone. A member with no field is reported, unless its type is a `struct` or `union` body and nothing else: C23's anonymous member. The body of an `enum` or an `enum union` must not be empty.

A qualifier after the last bracket of a run applies to the whole run. A qualifier between two brackets (`int[3] const [4]`) is rejected: the spec does not say whether it ends the run.

## Declarations

A declaration is attributes, specifier keywords (`static`, `extern`, `constexpr`, `auto`, `thread_local`, `register`, `inline`, `_Noreturn`, `alignas(...)`), a type, then a name. `name(` or `name<` starts a function (`FnDecl`, with a `Block` when it is a definition). Anything else is a list of variables (`VarDecl`). With `auto` and a name followed by `=`, `;` or `,` there is no type: C23's `auto x = 1;`.

`.c6` and `.c6i` share the grammar: a function with no body, a variable with no initializer and `type N;` all parse, and a later phase says where each is allowed.

C spellings are recognised where that is cheap and reported with the C6 spelling: `char buf[16]`, `int (*f)(int)`, `int *p, *q`, `struct name { ... }`, `struct name`. For brackets after a name (`Types.c_array_declarator`) what to write depends on what is declared, so `Types.declared_name` is told (`Grammar_intf.declaring`): `int a[] = { 1, 2 };` is `int[*] a`, a parameter `int xs[]` is a slice `int[] xs` or the pointer `int* xs` that C makes of it, a member `char data[];` is a flexible array member, and the name of a type definition has no type before it to move the brackets to.

## Modules

`Modules.module_declaration` reads what starts with `module`. `Decl.declaration_list` reads the declarations of a file, a module body and a module type written in place: one grammar for all three, and what is allowed where is checked later.

- `ModuleDecl` is `module`, a name, then `FunctorParams` when it is a functor, a `ModuleAscription`, and one of: a `ModuleBody`; `=`, a module expression and `;`; or `;` alone, for a functor declared without its body.
- `ModuleTypeDecl` is `module type`, a name, then an `MtBody`, or `=`, a module type and `;`.
- A module type is `MtPath` (a `Path`), `MtWith` (a `Path` and `TypeBindings`, each `TypeBinding` being `N = type`) or `MtBody` (`{ declarations }`).
- A module expression is `MePath`, an `EMacro`, `MeApply` (a `Path` and `ModuleArgs`, whose arguments are `Path`s) or `MeSwitch`, which holds `ModuleCase`s: `case e:` or `default:`, a module expression and `;`.

```
module os : OS = switch (target::os) { case 1: #include "a"; default: f(b); };
```

is:

```
ModuleDecl
  'module'
  'os'
  ModuleAscription
    ':'
    MtPath
      Path 'OS'
  '='
  MeSwitch
    'switch' '(' EPath ')' '{'
    ModuleCase 'case' ELit ':' EMacro ';'
    ModuleCase
      'default'
      ':'
      MeApply
        Path 'f'
        ModuleArgs '(' Path ')'
      ';'
    '}'
  ';'
```

Rejected, each in a named helper:

- `module m;` and `module m : S;`: the grammar gives no such form. A functor declared without its body must have an ascription, as the grammar requires.
- A functor bound with `=`, a body after `=`, type parameters on a module, parameters on a module type, a functor with no parameters.
- A functor argument that is not a module path.
- `Undecided` holds what `SPEC.md` leaves open: an application as an argument (`f(g(x))`) and an application in a path (`f(a)::T`). The second is recognised after the arguments of a functor application, after a function suffix in a type, and after a call in an expression. In a type it calls `commit`, since `name(args)::` is nothing else either.
- A `module` in a function body is reported and then read as usual.
- OCaml's spellings, recognised by shape and not by name, since `functor`, `with`, `sig` and `end` are ordinary identifiers: `= struct`, `name (name :` as a module expression, a name and `type` after a module type, and `.` between the names of a module path. `sig ... end` has no shape of its own and gets the error for a missing `;`.
- In a module switch, a case that is not a module expression is skipped to the next `case`, `default` or `}`.

## The AST

`'k Ast.node` is a `Cst.Node.t` with a phantom tag. `Cast.category` classifies every CST kind in one exhaustive match, and the casts (`decl`, `specifier`, `suffix`, `expr`, `stmt`) are built on it.

`Ast` is the library's one public module, and its interface is `Ast_intf.S`. The code is in the modules it includes: `Cast` (the casts), `Children` (finding a view's children, used by the rest and not exported), and `Decl_views`, `Module_views`, `Type_views`, `Stmt_views` and `Expr_views`, each holding the accessor modules of its part of the language and sealed by its part of `Ast_intf.S`. Accessors find children by kind and by the tokens around them and return options or lists, so a broken tree gives `None`, never an exception. `Ast.ty` is the one type that is not a view: it is computed from a `Type` node by `Type.structure`.

## Left to later phases

What the parser accepts because only a later phase can tell:

- A variable-length array. `int[n] xs;` parses, as the length of an array is an expression and whether it is constant is known once names are resolved (`test/cases/syntax/variable_length_array.c6`). The phase that evaluates constants rejects it.
- A flexible array member has no spelling here: `char data[];` is C's declarator and is reported as not supported yet, and `char[] data;` is a member that is a slice.

## Judgement calls

Each is a choice the documents do not make, to confirm with the language owner. The expect test "judgement calls" in `lib/parser/test/parser_test.ml` pins those with no case named.

- `int f(void);` parses, with `void` as the type of one unnamed parameter.
- A variadic function declared without a body is rejected as not supported yet (`function_variadic_not_supported.c6`).
- `a ? b : c = d` and `a + b = c` parse as assignments. Whether the left side can be assigned to is for a later phase.
- `(T)-1`, `(T)(x)`, `(T)*p` and `(T)&y` keep their meaning as C expressions: a subtraction, a call, a multiplication and a bitwise and.
- Where an operand of `sizeof` or a macro argument reads as a type and as an expression, and no neutral form covers it, the type is kept: `#f(a < b > (c))`.
- `int() const k;` parses: a qualifier may follow any suffix.
- `Vec<auto> v;` parses: where `auto` may be a type argument is for a later phase.
- A macro invocation that is a statement or a declaration needs its `;` (`macro_statement_missing_semicolon.c6`, `macro_declaration_missing_semicolon.c6`).
- The type of a compound literal is given by the AST as it was read, a type or the neutral form. Only a type is meaningful there.
- An anonymous member is one whose type starts with `struct` or `union` and ends with its body. `const struct { ... };` needs a name (`member_without_name.c6`).
- An attribute list keeps C23's empty entries, so `[[a,]]` parses, while every other list rejects a trailing comma except enumerators and braced initializers (`list_trailing_comma.c6`, `trailing_comma_allowed.c6`).
- `[[gnu::fallthrough]]` is reported as `[[fallthrough]]` is.
- `struct foo;` is reported once as C's forward declaration (`c_tag_forward_declaration.c6`).
- OCaml's `sig ... end` gets no message of its own (`module_type_ocaml_sig.c6`).
- When a block item that starts with a name parses neither as a declaration nor as an expression, the errors of the reading that gets further are reported, and the declaration's when they get as far (`declaration_or_expression_neither.c6`).
- A storage class on a member is reported, and whether the member is read after it goes by the layout (`member_storage_class.c6`).
- `x = a ## b;` gets two errors: the lexer reports `##` and drops it, and the parser then sees `a b` (`token_paste.c6`). `#  define A 1` gets two as well, one for the space and one for the directive (`hash_spaced_from_name.c6`).
- A raw identifier that holds no name keeps its text as written, and an unterminated one that starts with a name keeps the name (`raw_identifier_empty_in_message.c6`).
- Looking past the end-of-file token sees it again. It is the one clamp in the machinery, and a position past the end raises.

## Not done

Each is one function to replace:

- Attributes after a type or a name (`int x [[a]]`). They are parsed before a declaration, a parameter, a member, a statement and after an enumerator's name.

An expression parsed inside a speculative type must be wrapped in `shield` or `memoised`, as the array length is.