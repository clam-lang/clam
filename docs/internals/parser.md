# Parser

`Parser.parse_file : Token.t list -> Cst.t * Source.Diagnostic.t list` turns the lexer's tokens into a lossless tree and diagnostics. It is pure, takes `.clm` and `.clmi` files alike, and never raises on bad input. `Parser.Stuck` means a bug in the parser.

This document covers types, declarations, modules, statements, expressions and macro invocations.

## Layout

- `lib/stdx`: the project's additions to the standard modules (`List.fold`, `Option.and_then`, `String.take`, `String.drop`, `String.slice`, `Sys.args`), opened in every library by its `dune` file.
- `lib/cst`: the tree. `Green.t` is `{ kind; children }`, a child being a token or a tree. `Node.t` is a green node with its parent. `Dump` prints a tree for tests, `Tokens.of_tree` gives a tree's tokens in order, and `Tokens.lossless` says whether a tree holds every token it was parsed from.
- `lib/parser/machinery` (library `machinery`): the token cursor, events, diagnostics, the brackets matched, FIRST and recovery sets, `delimited`, `junk`. No grammar except `path`.
- `lib/parser/lookahead` (library `lookahead`): where a type ends and whether a statement begins as a declaration, found without reading (see "Looking ahead").
- `lib/parser`: the grammar. `Attrs`, `Directive` and `Undecided` are plain modules. `Types`, `Expr`, `Decl`, `Stmt` and `Modules` need each other, so each is a functor over the others' signatures (`grammar_intf.ml`), and `parser.ml` ties them with `module rec`.
- `lib/ast`: typed views over CST nodes.

## Events and marks

The grammar does not build trees. It appends events to a list: `Open kind`, `Close` and `Advance` (the next token). `build` replays the list into a green tree.

`open_ st` appends an `Open` with no kind and returns a mark, its index. `close st m kind` sets the kind at the mark and appends `Close`. A node that is never closed has no kind, and building it raises. `open_before st m` opens a node before an earlier mark, which is how a node gets a parent after it is parsed: `a + b` parses `a`, then wraps it. No event moves for it: a `Wrap` event is appended, and the event at the mark records that the `Wrap` opens just before it (`state.wrappers`). `build` opens an event's wrappers before the event, the last one first, and passes over the `Wrap` where it lies. So a chain of binary operators costs time linear in its length.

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

Every token but `Eof` is in the tree, in order. The parser tests check that. The lexer always ends its tokens with an `Eof`, and `Machinery.make` raises when there is none.

## Errors and recovery

- `expected st what` reports at the current token and consumes nothing. Each error is about a token or a range of tokens (`Machinery.reported`), and a second error about the same one is dropped, so a missing piece that several rules notice is reported once. A `;` missing at the end of a line is about the token found on the next line and is shown at the end of the line, so it is dropped after another error at that token, and no step asks what has been reported.
- A node with a missing part still has its kind. A missing expression is an empty `ErrorTree`, so later children keep their place. No postfix operator is applied to a missing operand.

Recovery never changes how correct text is parsed. Once an error has been reported it may use the layout: which line a token is on, and how far it is indented. The rules, each in one helper of `Machinery` unless said otherwise:

- Skipping matches brackets by kind (`skip_to`, `skip_group`). A closing bracket closes the nearest bracket of its kind that was skipped, and the ones left open inside it are given up. A keyword that starts a declaration or statement ends an open parenthesis.
- `expect_semi`: a `;` missing before a token that starts a line is reported at the end of the line before, and nothing is skipped, so the next line is parsed as written. Otherwise what is in the way is skipped with `skip_to_end`: to a `;` or `}`, a keyword that starts a declaration or statement, or the end of the line. Nothing is skipped at the `)` or `]` of a bracket that the statement is inside (`at_enclosing_closer`), so `if (int x = 1, y)` is one error and its `)` is still read.
- `expect_name`: a keyword where a member, a case or a binding is named was meant as the name and is skipped, so `p.type = 1;` is one error. It is left when it starts a line or has a name after it, as it then begins what comes next.
- `at_stray_brace`: while skipping, a `}` in the middle of a line whose `{` is on an earlier line is skipped too. It is more likely a slip than the end of the block.
- `expect_closing`, which `bracketed` and `delimited` end with: a missing `)`, `]` or `}` also points at the bracket it should close. When the closing bracket is further on in the line, what is in the way is skipped up to it (`further_on_line`), so `f(a; b)` is one error.
- `delimited` parses `open elem, elem close`. After an element with no comma, or something that is no element, it skips to the next comma or the closing bracket when one is further on in the line (`skip_to_comma`), and otherwise ends the list. When there is neither, the rest of the line is skipped with it (`skip_rest_of_line`). A closing bracket of another kind that closes nothing around it is skipped (`at_stray_closer`). In `<...>` lists a missing `>` is more likely, and the list ends at once. A comma before the closing bracket is reported, as what the list holds is expected after it (`element_after_comma`, which the parameter list uses too), unless the caller allows it, as enumerator lists and braced initializers do, following C23.
- `junk` wraps a token that starts nothing in an `ErrorTree`, with the rest of its line or its brackets.
- `Decl.declaration_list`: a run of tokens that start no declaration is reported once. A statement there is taken to be the rest of a function that lost its header or its `{`: it is read as block items for as long as they are indented past the declarations around them, then its `}` (`Stmt.lost_statements`).
- `Decl.function_end`: after a function header with no `;` and no `{`, a statement keyword or a line indented past the function is read as the body, through its `}`.
- No clause of a `for` header starts with `{`, so a header that lost its `)` does not take the body for a clause.
- A `switch` or a module switch with no `{` still reads its cases. A `case` that is not directly in a `switch` is reported once and read with the clauses after it.
- A struct's member list ends at a keyword that starts a declaration or statement (but a storage class such as `static` that is on the line of the member before it, or starts a line no further left than the first member, is reported as a storage class on a member, which is then read), and a module switch's cases at one that starts a declaration and a line: the `}` is taken to be missing.
- A declared variable with no name does not read an initializer.
- Two beginnings of a block item that no expression has are taken for declarations, so that they are reported as what they are (`Lookahead.begins_declaration`): two names in a row and then `[`, which is C's array declarator (`T xs[3];`), and a type, a name, parameters and `{`, which is a function defined in a block. A `}` left out of a function puts every function after it in a block, and each is then one error.

`test/fuzz/fuzz.exe` is how these were found: it parses every file it is given cut short at each token, and with each token left out, written twice, or swapped with the next, renders every diagnostic, and with `--cascades N` prints the changes that add N or more diagnostics. It is not part of `dune runtest`.

`Report.render` gives a related span that touches the primary one as a note: Grace fails an assertion when asked to draw two labels with nothing between them, as for `g(;`.

## Looking ahead

The grammar is context free but not LR(1): the whole type comes before the declared name, so `T[4] buf;` and `xs[4] = 1;` differ only after the brackets. The parser does not backtrack. Where a name could start a type or an expression, `Lookahead` looks at the tokens ahead, and the parser then reads what is there once, as what it is. A statement is never read twice, and every error comes from that one reading.

`Lookahead.type_ st position` finds the type that starts at a position: where it ends, and its shape (see "Type or expression"). It appends no event, reports nothing and burns no fuel (`Machinery.kind_at`). What it accepts is what `Types.type_` reads without an error:

- qualifiers, then a path with `<...>` type arguments, each of them a type or `auto`, or a specifier that starts with a keyword;
- then any run of `*`, `?`, `[...]`, `(...)` and qualifiers. The parentheses hold parameters: attributes, a type and a name or none, with `...` last. `(` before `*` ends the type, as it starts C's function pointer declarator. `::` after the parentheses goes on with a path (`f(a)::T`), which the parser reports as not decided.

What it skips without checking, going by the brackets alone (`Machinery.closing`):

- What is between `[` and `]`. An array length is an expression, and the scan reads no expressions. It only looks for `..` directly inside the brackets, which makes them a slice (`xs[a..b]`) and no type.
- After `struct`, `union`, `enum` and `enum union`: a tag, the type an enum is based on, and a body in braces, each of which may be missing. Which of them may come together is for the parser.
- The parentheses of `typeof`, `typeof_unqual`, `_Atomic` and `_BitInt`, and of attributes.

A type that starts with one of those keywords is a type whatever the scan finds, since no expression starts with one. The scan only has to find where such a type ends when it is a type argument or a parameter.

`Machinery.closing` gives the bracket that closes an opening bracket. `Machinery.make` finds them all in one pass: a closing bracket closes the nearest open bracket of its kind, and the brackets left open inside that one are closed by nothing. So skipping a group costs one step, however much is in it, and a scan is linear in the tokens it looks at. Scans start at a statement, after `(` and at an operand, and no scan starts inside what another one looked at, only inside what it skipped. `lib/parser/test/nesting_test.ml` parses 20,000 levels of each form that never closes.

A type inside a type counts a level, as in the parser, and past the limit (see "Nesting") there is no type, so the scan uses a bounded amount of stack.

### Every use

1. `Lookahead.begins_declaration`: a block item that starts with a name (`Stmt.name_item`), the first clause of a `for` (`Decl.declares`, which takes attributes to begin one too), and what follows the `(` of `if`, `switch` and `while` (`Decl.header_declaration`). It is a declaration when it begins with a type, then a name, then `=`, `;` or `,` (`SPEC.md` section 3). So `T * x;`, `foo(a, b) * c;` and `a < b > c;` are declarations, and `T (x);`, `x = 1;`, `a * b + c;`, `a * b(c);` and `a < b && c > d;` are expressions. Only the beginning decides: `a ? b = c : d;` is a declaration of `b` with the type `a?`, and the `:` is an error. That error has notes that say so (`Decl.conditional_as_declaration`), whenever a declaration in a block has a type that starts with a name and ends with `?`, and a `:` where it should end.
2. `Lookahead.type_before` in `Types.name_operand`: an operand of `typeof`, `alignas`, `sizeof` or `alignof`, or a macro argument, that starts with a name. When a type is there and what follows it ends the operand, the operand is a `Type` if only a type has that shape and a `TypeOrExpr` if an expression has it too. Otherwise it is an expression.
3. `Expr.paren_name`: `(` then a name, where an expression is expected. `(T){ 1 }` and `(Vec<int>){}` are compound literals and `(x)` is an expression. A type before the `)` that only a type could be (`(T*)`) is read as a type. One that an expression could be too (`(T)`, `(T[2])`, `(f(x))`) is read as a `TypeOrExpr` before `{` and before what only a cast could have after it (`Expr.shows_type`), and as an expression otherwise.
4. `Expr.parenthesised_start`: `sizeof (`. C23 gives `sizeof unary-expression` and `sizeof ( type-name )`, and they differ only after the `)`. When the parentheses hold what could be a type or an expression and a postfix operator follows (`sizeof (x)[0]`), the operand is an expression that starts with the parentheses. Otherwise the parenthesised operand is read as in use 2, and a `{` or a postfix operator after it makes the parentheses its first node, with `open_before`.
5. `Lookahead.attributes` in `Stmt.at_case_label`: `[[` directly inside a `switch`. Attributes come before a label and before a statement, and a label ends the case clause before it while a statement goes into it, so the attributes are looked past by their brackets.

A block item or an operand that starts with a token only a type or declaration can start (`int`, `const`, `struct`, `type`, `static`, ...) is read as that with no looking ahead. At file level everything is a declaration.

## Nesting

`nested st ~too_deep f` counts levels: it is around `Expr.unary`, the middle and right operands of `?:`, `Types.type_`, `Types.neutral`, `Stmt.block_item`, `Decl.declaration` and `Modules.module_expr`, the rules that contain themselves. Past 4096 levels it reports "nesting limit reached" and runs `too_deep`, which skips what is there (`skip_element`, or `stray` for a statement or declaration). It is reported once until the level above the deepest is left, since the operands beside the one that was too deep are as deep. The skip ends at a `:` that no skipped `?` is waiting for, so the `?:` around it still finds its `:`. An `else if` chain counts a level for each `if`, since the tree nests that way.

OCaml 5 grows the stack on the heap, and three million nested parentheses parsed without overflowing before the limit was added. The limit is there so that this does not depend on the stack's size, and so that later phases get a tree of bounded depth.

## Type or expression

`Lookahead.type_` gives the shape of the type it finds:

- `Type_only`: it has a qualifier, a keyword, type arguments, `*`, `?`, `[]`, `[*]` or a named parameter. Nothing but a type.
- `Name_like`: a path, then `[e]` any number of times. Also an expression.
- `Call_like`: as `Name_like` but with `(a, b)` somewhere. A function type, or a call.

`type_or_expr st ~stop` reads a `Type` node for `Type_only` and an expression when no type is there. For `Name_like` and `Call_like` it reads one `TypeOrExpr` node: a `Path`, then `NeutralIndex` (`[e]`) and `NeutralArgs` (`(a, b)`) groups, where each argument is again a `TypeOrExpr`. So `sizeof(f(x, y[2]))` is:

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

Where both fit, the type wins, so a macro argument or operand `a < b > (c)` is the type `a<b>(c)`. The length of an array is not checked by the scan, so an operand with a mistake between its brackets (`sizeof(xs[0 0])`) is a `TypeOrExpr` with the error inside it.

## Expressions

`Expr` is a precedence climber over C23's levels. A cast is read where a parenthesised operand is, and its operand is a `unary`. `E.expr` is any expression. Assignment is not an operator: `E.expression_or_assignment` reads the target as a conditional-expression and, when an assignment operator follows, the operator and the value. `Stmt` calls it for an expression statement, and closes an `AssignStmt` in place of an `ExprStmt`. `E.item` is the same for one of a list in a `for`, and leaves a comma to `Stmt`. An assignment operator met anywhere else is reported once by `Expr.misplaced_assignment`, which reads the whole chain into an `ErrorTree` so that nothing follows from it (`assignment_in_expression.clm`).

- `sizeof` takes a unary expression or a parenthesised `type_or_expr` (`ESizeof`). A comma after an expression operand, `sizeof(a, b)`, is reported as the comma operator. `alignof` takes a parenthesised `type_or_expr`, and an operand that can only be an expression is an error, as C23 gives `alignof` a type.
- `xs[i]` is `EIndex` and `xs[a..b]` is `ESlice`, with either bound missing. `..` anywhere else is reported by `Expr.whole`, which every expression that is not an operand of another goes through.
- A compound literal is `ECompound`: `(`, a `Type` or `TypeOrExpr`, `)`, then an `EBraced`. A parenthesised type that is only a type and has no `{` after it is an error.
- A cast is `ECast`: `(`, a `Type` or `TypeOrExpr`, `)`, then the operand. After a type that is only a type (`(int)x`, `(T*)p`) anything that starts an expression is the operand. After one that could be an expression (`(T)`), `Expr.shows_type` looks for what cannot go on from an operand: a name, a literal, `~`, `sizeof`, `alignof`, a macro, or `!` before one of these. It looks past parentheses that could be a cast too, so `(T)(U)x` is two casts, as no operand follows a call. `(x)(y)`, `(a) - b`, `(a) * b` and `(p)!` are a call, two binary operators and a postfix `!`, also when the name is a type: `Check` then makes the call a cast and reports the others (`check.md`).
- A braced initializer is a primary expression, so it parses wherever an expression does. Whether its type is known there is checked later.
- A run of adjacent string literals with one prefix is one `ELit`. A run with different prefixes is reported as not decided.
- `E.expression` is C23's expression, used where a comma would be the comma operator: an expression statement, `return`, parentheses, an index, a condition, a `case` label. A comma there is reported: there is no comma operator.

### C spellings

Each is reported with what to write, and read far enough that the next mistake is still found:

- `p->x` is read as `p.x`, with the `->` left in the `EMember`, where the views do not show it.
- `x?.m` is read as an operand and three tokens in an error tree. `?.` is not a token, so `a?.5:b` keeps its C meaning.
- `T*??` is read as a type with a second `?`, which is reported. `p ?? q` never starts a type: only what could not be an expression can be followed by `??` in one.
- `f<int>(x)`: `<` then a keyword that only a type starts with is reported as type arguments with no `::`. With a named type, `f<T>(x)` is two comparisons.
- `typedef`, at file level and in a block, is skipped to its `;`. When it is a plain type and a name on one line, the help gives the `type` definition to write.
- `_Generic` is reported as not supported yet.

## Statements

`Stmt.block_item` reads attributes, then a declaration or a statement. A name starts a label when `:` follows it, and otherwise a declaration or an expression statement, by how it begins (use 1 under "Looking ahead"). `Stmt.statement` is the body of `if`, `else`, a loop, `defer` or a label: it is a block item, and a declaration there is reported, as C23 does not allow one without a block.

- `if`, `switch`, `while` and `do` hold a `CondHeader`: the parentheses, with a declaration, a condition, or both (C2y's selection header). `if (int n = f(); n > 0)` has a `VarDecl` ending in `;` and then an expression. `if (T*? p = g())` has only a `VarDecl`, with no `;`; it declares one variable, which must have an initializer. `while` takes the same header (`while (int c = next(); c != end)`). `do` reads the same header after its `while` and reports a declaration in it (`Stmt.declaration_in_do_while`), after the `)`, so that an error where the declaration ends is reported once.
- `for` holds a `ForHeader`: the first clause is always a node (a declaration, a `ForList` or an `EmptyStmt`, each with its `;`), then the condition, `;` and the step, a `ForList` with no `;`. A `ForList` holds expressions and `AssignStmt`s with no `;`, separated by commas.
- `switch` holds `CaseClause`s directly in its braces. A clause is one or more `CaseLabel`s and then the block items they share. A label is attributes, then `case expression :`, `case` with a `CasePattern`, or `default :`. A `.` after `case` starts a `CasePattern` (`.rect`, `.rect(r)`, `.rect(*r)`), as no expression starts with one. A `case` or `default` reached as a block item is somewhere else, and is reported. A block item before the first label is reported once.
- A `LoopStmt` is `loop` and a `Block`. Anything else after `loop` is one error, and is skipped to the end of its statement (`Stmt.loop`).
- A `LabeledStmt` is `name :` and a loop or a `switch`. A label on anything else is reported and what follows is read as a block item.
- `break` and `continue` take an optional label. `defer` takes a statement with no label, as in the C defer specification. `[[fallthrough]];` is an `AttrDecl`, as any attributes with only a `;` after them are.
- `goto` and an `else` with no `if` are reported, each with what to write.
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

An invocation is `EMacro`: the `#name` token, then nothing, an `ELit` (a string, or a run of them), or `MacroArgs`. A string literal or a `(` after the name always belongs to it. Each argument is read with `type_or_expr`, so it is a `Type`, an expression or a `TypeOrExpr`. `#to_enum(int, x)` is:

```
EMacro
  '#to_enum'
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

The lexer gives `>` as single tokens with `spacing`. In a type, each `>` closes one argument list, so `Vec<Vec<int>>` needs nothing special. In an expression `Expr.gt_operator` looks at the tokens after a `>`: a joined `>` makes `>>`, a joined `=` makes `>=`, and both make `>>=`. The operator's tokens stay separate children of the `EBinary` or `EAssign` node. `Ast.Expr_binary.op` reads them back as `Arithmetic Shr` or `Comparison Ge`. `x > = 1` is an error.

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

A `Member` of a `struct`, `union` or `enum union` body is a type and then `MemberDeclarator`s, each a name, a name and a bit-field width, or a width alone. A member with no declarator is reported, unless its type is a `struct` or `union` body and nothing else: C23's anonymous member. The body of an `enum` or an `enum union` must not be empty.

A qualifier after the last bracket of a run applies to the whole run. A qualifier between two brackets (`int[3] const [4]`) is rejected: the spec does not say whether it ends the run.

The type in a `TypeDef` cannot be qualified itself. `Types.type_with_qualifier` gives the qualifier of the whole type, which `suffixes` keeps through `[N]` and drops at any other suffix, and `type_in_definition` reports it.

## Declarations

A declaration is attributes, specifier keywords (`static`, `extern`, `constexpr`, `auto`, `thread_local`, `register`, `inline`, `_Noreturn`, `alignas(...)`), a type, then a name. `name(` or `name<` starts a function (`FnDecl`, with a `Block` when it is a definition). In a block a function is still read, declared or defined, and reported once: it must be declared at module level (`Decl.function_in_block`). That is for a type that starts with a keyword, and for a definition. `Node* find(Key);` in a block is an expression statement, as `(` after the name does not begin a declaration. Anything else is a list of variables (`VarDecl`). With `auto` and a name followed by `=`, `;` or `,` there is no type: C23's `auto x = 1;`. Such an `auto` can have qualifiers and storage classes around it in any order, as in `const static auto x = 1;`. The qualifiers are tokens of the `VarDecl` (`Var_decl.qualifiers`). `Lookahead.infers_type` scans to the name before anything is read, as the qualifiers in `auto const int x = 1;` belong to a `Type`. `const auto* x` and the like are not an `auto` with a name after it, so they are read as a type and reported.

`.clm` and `.clmi` share the grammar: a function with no body, a variable with no initializer and `type N;` all parse, and a later phase says where each is allowed.

C spellings are recognised where that is cheap and reported with the Clam spelling: `char buf[16]`, `int (*f)(int)`, `int *p, *q`, `struct name { ... }`, `struct name`. For brackets after a name (`Types.c_array_declarator`) what to write depends on what is declared, so `Types.declared_name` is told (`Grammar_intf.declaring`): `int a[] = { 1, 2 };` is `int[*] a`, a parameter `int xs[]` is a slice `int[] xs` or the pointer `int* xs` that C makes of it, a member `char data[];` is a flexible array member, and the name of a type definition has no type before it to move the brackets to.

## Modules

`Modules.module_declaration` reads what starts with `module`. `Decl.declaration_list` reads the declarations of a file, a module body and a module type written in place: one grammar for all three, and what is allowed where is checked later.

- `ModuleDecl` is `module`, a name, then `FunctorParams` when it is a functor, a `ModuleAscription`, and one of: a `ModuleBody`; `=`, a module expression and `;`; or `;` alone, for a functor declared without its body.
- `ModuleTypeDecl` is `module type`, a name, then an `MtBody`, or `=`, a module type and `;`.
- `UsingDecl` is `using`, then `module` and a `Path`, or a `Path` of two names or more, or a `Path`, `::` and `UsingNames` (`{a, b}`). One in a function body is reported and then read as usual, as a `module` is.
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
- `using name;`, `using m::*;`, and C++'s `using T = int;` and `using namespace m;`, the last recognised as two names in a row.
- `Undecided` holds what `SPEC.md` leaves open: an application as an argument (`f(g(x))`) and an application in a path (`f(a)::T`). The second is recognised after the arguments of a functor application, after a function suffix in a type, and after a call in an expression. `Lookahead.type_` takes it for part of the type, since `name(args)::` is nothing else either.
- A `module` in a function body is reported and then read as usual.
- OCaml's spellings, recognised by shape and not by name, since `functor`, `with`, `sig` and `end` are ordinary identifiers: `= struct`, `name (name :` as a module expression, a name and `type` after a module type, and `.` between the names of a module path. `sig ... end` has no shape of its own and gets the error for a missing `;`.
- In a module switch, a case that is not a module expression is skipped to the next `case`, `default` or `}`.

## The AST

`'k Ast.node` is a `Cst.Node.t` with a phantom tag. `Cast.category` classifies every CST kind in one exhaustive match, and the casts (`decl`, `specifier`, `suffix`, `expr`, `stmt`) are built on it.

`Ast` is the library's one public module, and its interface is `Ast_intf.S`. The code is in the modules it includes: `Cast` (the casts), `Children` (finding a view's children, used by the rest and not exported), and `Decl_views`, `Module_views`, `Type_views`, `Stmt_views` and `Expr_views`, each holding the accessor modules of its part of the language and sealed by its part of `Ast_intf.S`. Accessors find children by kind and by the tokens around them and return options or lists, so a broken tree gives `None`, never an exception. `Ast.ty` is the one type that is not a view: it is computed from a `Type` node by `Type.structure`.

## Left to later phases

What the parser accepts because only a later phase can tell:

- A variable-length array. `int[n] xs;` parses, as the length of an array is an expression and whether it is constant is known once names are resolved (`test/cases/syntax/variable_length_array.clm`). The phase that evaluates constants rejects it.
- A flexible array member has no spelling here: `char data[];` is C's declarator and is reported as not supported yet, and `char[] data;` is a member that is a slice.

## Judgement calls

Each is a choice the documents do not make, to confirm with the language owner. The expect test "judgement calls" in `lib/parser/test/parser_test.ml` pins those with no case named.

- `int f(void);` parses, with `void` as the type of one unnamed parameter.
- A variadic function declared without a body is rejected as not supported yet (`function_variadic_not_supported.clm`).
- `a ? b : c = d;` and `a + b = c;` parse as assignment statements. Whether the left side can be assigned to is for a later phase.
- After a comma that was reported as the comma operator, assignments are read without a second error, so `i = 0, j = 0` is one error (`comma_operator.clm`).
- `(T)-1`, `(T)(x)`, `(T)*p` and `(T)&y` keep their meaning as C expressions: a subtraction, a call, a multiplication and a bitwise and.
- Where an operand of `sizeof` or a macro argument reads as a type and as an expression, and no neutral form covers it, the type is kept: `#f(a < b > (c))`.
- `int() const k;` parses: a qualifier may follow any suffix.
- `Vec<auto> v;` parses: where `auto` may be a type argument is for a later phase.
- A macro invocation that is a statement or a declaration needs its `;` (`macro_statement_missing_semicolon.clm`, `macro_declaration_missing_semicolon.clm`).
- The type of a compound literal is given by the AST as it was read, a type or the neutral form. Only a type is meaningful there.
- An anonymous member is one whose type starts with `struct` or `union` and ends with its body. `const struct { ... };` needs a name (`member_without_name.clm`).
- An attribute list keeps C23's empty entries, so `[[a,]]` parses, while every other list rejects a trailing comma except enumerators and braced initializers (`list_trailing_comma.clm`, `trailing_comma_allowed.clm`).
- `struct foo;` is reported once as C's forward declaration (`c_tag_forward_declaration.clm`). `Types.type_kind` says when a type had such a tag, and then no name is expected before the `;` (`c_tag_without_name.clm`).
- OCaml's `sig ... end` gets no message of its own (`module_type_ocaml_sig.clm`).
- The parentheses after the `while` of a `do` are read as those of `if`, `switch` and `while`, and a declaration there is then reported. So `do { } while (a ? b = c : d);` is an error, though `SPEC.md` gives that header as an expression (`do_while_declaration.clm`).
- `T xs[3];` and `T f(U x) { ... }` in a block are read as declarations, to be reported as C's array declarator and as a function in a block. Neither is an expression, so no program changes its meaning (`block_c_array_declarator.clm`, `function_in_block.clm`).
- A statement that is broken is reported as what its beginning makes it. `Vec<int v;` and `Vec<T>[] = e;` do not begin with a type and then a name, so they are reported as expressions (`declaration_begun_then_broken.clm`).
- A storage class on a member is reported, and whether the member is read after it goes by the layout (`member_storage_class.clm`).
- `x = a ## b;` gets two errors: the lexer reports `##` and drops it, and the parser then sees `a b` (`token_paste.clm`). `#  define A 1` gets two as well, one for the space and one for the directive (`hash_spaced_from_name.clm`).
- A raw identifier that holds no name keeps its text as written, and an unterminated one that starts with a name keeps the name (`raw_identifier_empty_in_message.clm`).
- Looking past the end-of-file token sees it again. `Machinery.nth` and `kind_at` both do this, and the parser itself never moves past that token.

## Not done

Each is one function to replace:

- Attributes after a type or a name (`int x [[a]]`). They are parsed before a declaration, a parameter, a member, a statement and after an enumerator's name.
