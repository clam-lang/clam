# Parser

The parser turns the tokens of one file into a tree, and says what is wrong with them. `Parser.parse_file` takes the tokens of a `.clm` or a `.clmi` file, which have the same grammar. It is pure and never raises for a wrong program: there is always a tree.

```
 Lexer
   |  Token.t list, with Eof at the end
   v
 Parser.parse_file          looks at nothing but these tokens
   |
   +--> Cst.t               a tree that holds every token but Eof
   +--> diagnostics         in the order in which they were found
   |
   v
 Ast                        views over the tree, for the later phases
```

In this document:

- [A small program](#a-small-program), from tokens to a tree
- [Events](#the-grammar-makes-a-list-of-events-and-not-a-tree): how the tree is built
- [Expressions](#expressions): operators, assignments, casts, `sizeof` and `>>`
- [Types](#types)
- [Declarations](#declarations)
- [Statements](#statements)
- [Modules](#modules)
- [Macro invocations](#macro-invocations), and the directives of C
- [Looking ahead](#looking-ahead): how a declaration is told from an expression, and [every place that looks ahead](#every-place-that-looks-ahead)
- [Type or expression](#type-or-expression): what happens where the parser cannot tell
- [Recovery](#recovery), with every rule:
  - [what holds for every mistake](#what-holds-for-every-mistake)
  - a missing [`;`](#a-missing-), [name](#a-missing-name) or [bracket](#a-missing-bracket)
  - a mistake in [a list](#a-mistake-in-a-list), and [something that starts nothing](#something-that-starts-nothing)
  - a lost brace of [a function](#a-function-that-lost-a-brace-or-its-header), [a `switch`](#a-switch-that-lost-a-brace) or [a `struct`](#a-struct-that-lost-its-)
  - [something small](#something-small-that-is-missing-or-too-much)
- [Nesting](#nesting-is-limited-to-4096-levels)
- [The AST](#the-ast-is-a-set-of-views-over-the-tree)
- [What is left to later phases](#what-is-left-to-later-phases)
- [Adding a construct](#adding-a-construct)
- [Judgement calls](#judgement-calls), which the language owner has not confirmed
- [Not done](#not-done)
- [Where to look](#where-to-look) in the code

The parser knows no names, so an example needs no declarations to be parsed. A line in a table below is a statement in the body of `void f() { }`, or a declaration of a file, unless something else is said.

## A small program

```c
type Cell = int;

int sum(int n) {
    Cell[2] cells = { n, 2 };
    cells[0] = n * 2;
    return cells[0];
}
```

**The file.** Everything in a file is a declaration, and its first tokens say which kind it is. `type` starts a type definition. `int` starts a type, then come a name and a `(`, so `sum` is a function.

**The body.** `return` shows at once what it starts. The other two lines start with a name, and look the same for four tokens:

```
Cell  [ 2 ]  cells  =  { n, 2 };     a name is next: a declaration
cells [ 0 ]  =  n * 2;               no name is next: an assignment
-----------  ^
could be a   what decides
type
```

The parser looks past the brackets before it reads anything. Then it reads the line once, as what it is.

**The tree.** These are the trees of the two lines, as `Cst.Dump` prints them. A token is in quotes, and what is not is the kind of a node:

```
VarDecl                          AssignStmt
  Type                             EIndex
    TyName                           EPath
      Path 'Cell'                      Path 'cells'
    ArraySuffix                      '['
      '['                            ELit '0'
      ELit '2'                       ']'
      ']'                          '='
  Variable                         EBinary
    'cells'                          EPath
    '='                                Path 'n'
    EBraced                          '*'
      '{'                            ELit '2'
      InitItem                     ';'
        EPath
          Path 'n'
      ','
      InitItem
        ELit '2'
      '}'
  ';'
```

The tree is lossless: it has every token but `Eof`, in order, and so every `;` and bracket. The tests of the parser check this for the programs that they parse. Comments and white space are not in it.

The lexer always ends its tokens with an `Eof`. `Machinery.make` raises when there is none.

## The grammar makes a list of events, and not a tree

In `n * 2`, that `n` is the left side of a product is known only at the `*`. By then `n` has been read. So the parser notes what it does in a list, and makes the tree of the list at the end.

The events are that a node opens, that a node closes and that the next token is read. A node can also open before an earlier event, which is a `Wrap`. This is how `n` gets its `EBinary` after it is read. `lib/parser/machinery/machinery.mli` shows the events of `a + b * c` and the tree that `build` makes of them.

Two things are not obvious there:

- **The kind of a node is given when it is closed.** It is often not known before: `xs[a]` and `xs[a..b]` start the same. A node that is never closed has no kind, and `build` raises, as that is a bug in the grammar.
- **No event is moved for a `Wrap`.** It is added at the end of the list, and the earlier event only remembers that the `Wrap` opens before it. An event can be wrapped again and again, as in `a + b + c + d`, and the last wrapper opens first. So a chain of operators costs time linear in its length.

### A parser that makes no progress stops

A loop in the grammar that reads nothing would run forever. So the parser can look at a token 256 times without reading one, and then raises `Parser.Stuck`. That is always a bug in the parser, whatever the program was.

Leaving a level of nesting starts the count again, but only the first time since a token was read. After `((((` and the end of the file, every level looks at the same token on its way out. That is no loop, as a loop cannot leave the same level twice.

## Expressions

### An operator takes the operands that bind tighter

Each operator between two operands has a level. A higher one binds tighter. The order is that of C23, with `??` added:

| Level | Operators | Groups to the |
|---|---|---|
| 13 | `*` `/` `%` | left |
| 12 | `+` `-` | left |
| 11 | `<<` `>>` | left |
| 10 | `<` `<=` `>` `>=` | left |
| 9 | `==` `!=` | left |
| 8, 7, 6 | `&`, then `^`, then `\|` | left |
| 5, 4 | `&&`, then `\|\|` | left |
| 3 | `??` | right |
| 2 | `?:` | right |
| 1 | an assignment, which is reported in an expression | |

The table is in [lib/infix](../../lib/infix/infix.mli), as the formatter needs it too.

`Expr.expr_at st level` reads an operand, and then every operator after it whose level is `level` or higher. The right side of an operator that groups to the left is read one level higher. For `a + b * c - d`:

```
expr_at 1        reads a, sees + (12, enough)
  expr_at 13     reads b, sees * (13, enough)
    expr_at 14   reads c, sees - (12, too low): gives c
                 has b * c, sees - (12, too low): gives b * c
                 has a + b * c, sees - (12, enough)
  expr_at 13     reads d: gives d
                 has (a + b * c) - d
```

The right side of `??` and `?:` is read at the operator's own level, so `a ?? b ?? c` is `a ?? (b ?? c)`. What is between `?` and `:` is read as if it were in parentheses.

An operand is any prefix operators, then a primary such as a name or `(e)`, then any postfix operators such as `(x)`, `[i]`, `.m`, `++` and `!`. So `-a.b` is `-(a.b)`.

### An assignment is a statement

`=` and `+=` are not operators. An expression statement is read by `expression_or_assignment`. It reads the target as a conditional-expression, which stops in front of the `=`, and then reads the value. `Stmt` closes an `AssignStmt` in place of an `ExprStmt`.

One item in a list of a `for` is read the same way, by `expression_or_assignment_item`, which leaves a comma to `Stmt`. Anywhere else an assignment is reported once by `Expr.misplaced_assignment`. The whole chain goes into one `ErrorTree`, so nothing else follows from it (`assignment_in_expression.clm`):

```
x = a = b;                   AssignStmt
    ~~~~~                      EPath
    one error                    Path 'x'
                               '='
                               ErrorTree
                                 EPath
                                   Path 'a'
                                 '='
                                 EPath
                                   Path 'b'
                               ';'
```

### There is no comma operator

Two functions read a whole expression. They differ in what a comma after it means:

| Function | Used for | At a comma |
|---|---|---|
| `expr` | an initializer, and other places where a comma separates | stops |
| `expression` | `return`, parentheses, a condition, a `case` label | reports C's comma operator |

An expression statement and an index report it too. After a comma that was reported, assignments are read without another error. So `i = 0, j = 0;` is one error.

### A cast is told by what follows the parentheses

`(T)x` is a cast and `(a) - b` is a subtraction, and the parser does not know what `T` and `a` are. It goes by the tokens:

| Written | Read as | Because |
|---|---|---|
| `(int)-x` | cast | only a type can be in the parentheses, so anything that starts an expression is the operand |
| `(T*)p` | cast | the same |
| `(T)x` | cast | a name cannot go on from `(T)` |
| `(T)(U)x` | two casts | no operand follows a call |
| `(T)!x` | cast | `!` and then an operand |
| `(T)(x)` | call | it could be one |
| `(T)-1` | subtraction | it could be one, and so with `+`, `*` and `&` |
| `(p)!` | postfix `!` | no operand follows the `!` |
| `(T){ 1 }` | compound literal | a `{` follows |
| `(a * (b))` | product | as a type it would be a function type, and nothing can be cast to one |
| `(T*)` alone | error | a type is no expression |

What cannot go on from an operand is a name, a literal, `~`, `sizeof`, `alignof`, `_Generic`, a macro, or `!` before one of these. `Expr.shows_type` looks for it, also past parentheses that could be a cast too.

A call, a binary operator and a postfix `!` stay that in the tree when `T` turns out to be a type. `Check` then makes the call a cast and reports the others (see [check.md](check.md)).

A cast is an `ECast` and a compound literal an `ECompound` that ends in an `EBraced`. Both hold a `Type` or a `TypeOrExpr` in the parentheses. The operand of a cast is read by `Expr.unary`, so `(T)x + 1` is `((T)x) + 1`.

### `sizeof` takes a type or an expression

| Written | Read as |
|---|---|
| `sizeof x` | an `ESizeof` of a unary expression |
| `sizeof(int)` | a type |
| `sizeof(T)` | a `TypeOrExpr` (see "Type or expression") |
| `sizeof (x)[0]` | an expression that starts with parentheses |
| `sizeof (T){ 0 }` | the compound literal |
| `sizeof(a, b)` | an error: the comma operator |
| `sizeof int` | an error: the type needs parentheses |
| `alignof(a + 1)` | an error: C23 gives `alignof` only a type |

### `>>` is put together in an expression

The lexer gives each `>` as a token of its own, and says whether it is joined to the one before. In a type each `>` closes one list, so `Vec<Vec<int>>` needs nothing special. In an expression `Expr.gt_operator` looks at what is joined to a `>`:

| Written | Operator |
|---|---|
| `a > b` | `>` |
| `a >> b` | `>>` |
| `a >= b` | `>=` |
| `a >>= b` | `>>=` |
| `a > > b`, `a > = b` | an error: an operand is missing after the first `>` |

The tokens stay separate children of the `EBinary` or the `AssignStmt`. `Ast.Expr_binary.op` reads them back as `Arithmetic Shr` or `Comparison Ge`.

### Type arguments need a `::` in an expression

`<` opens type arguments where a type is expected, and after `::` in an expression, as in `f::<int, auto>(x)`. Otherwise it is less-than.

`f<int>(x)` is an error that says so, as no expression starts with `int`. `f<T>(x)` is two comparisons, and no error for the parser.

### Slices, braces and strings

- `xs[i]` is an `EIndex` and `xs[a..b]` an `ESlice`. Either bound can be missing.
- `..` anywhere else is reported by `Expr.whole`. Every expression that is not an operand of another goes through it.
- `{ 1, 2 }` is a primary expression, so it parses wherever an expression does. Whether its type is known there is checked later.
- String literals beside each other, `"a" "b"`, are one `ELit`. If their prefixes differ, that is reported as not decided.

### C spellings of an expression

Each is reported with what to write, and read far enough to find the next mistake:

| Written | Read as |
|---|---|
| `p->x` | `p.x`. The `->` stays in the `EMember`, and the views do not show it |
| `x?.m` | `x` and three tokens, in an `ErrorTree` |
| `f<int>(x)` | a call of an `ErrorTree`, with `f` and the type arguments in it |
| `_Generic(x, int: 1)` | an `ErrorTree`: not supported yet |

`?.` is not a token of its own. So `a?.5:b` keeps its meaning in C, which is `a ? .5 : b`.

## Types

### A type is a flat row in the tree

There are no declarators: the whole type is written before the name. A `Type` node holds its parts in the order of the source.

```
char  *  const  *            Type
 |    |    |    |              TyBasic 'char'
 |    |    |    +- suffix      PointerSuffix '*'
 |    |    +- qualifier        'const'
 |    +- suffix                PointerSuffix '*'
 +- specifier
```

There is one specifier, then any number of suffixes. Qualifiers can be anywhere between them, and before the specifier:

| Part | Nodes |
|---|---|
| specifier | `TyBasic` (`unsigned long`), `TyName` (`m::Vec<int>`), `TyStruct` (also for a `union`), `TyEnum`, `TyEnumUnion`, `TyTag` (`struct m::stat`), `TyTypeof` |
| suffix | `PointerSuffix` (`*`), `OptionalSuffix` (`?`), `ArraySuffix` (`[4]`, `[]`, `[*]`), `FnSuffix` (`(int)`) |
| qualifier | the token itself |

### `Ast.Type.structure` works out what the row means

It gives the type from the outside in, as `Ty_pointer`, `Ty_optional`, `Ty_array`, `Ty_slice`, `Ty_function`, `Ty_qualified` and `Ty_specifier`. Three rules do it:

- Suffixes apply from left to right.
- A qualifier applies to what is on its left, or to the specifier when it comes first.
- Brackets directly beside each other read as in C: the first one is the outermost array.

| Written | Structure |
|---|---|
| `Node*?` | optional of pointer to `Node` |
| `int[3][4]` | array of 3 of array of 4 of `int` |
| `int[][3]` | slice of array of 3 of `int` |
| `int[3]*[4][5]` | array of 4 of array of 5 of pointer to array of 3 of `int` |
| `void(Event* ev)*[]` | slice of pointer to function |
| `char* const*` | pointer to `const` pointer to `char` |
| `const char[]` | slice of `const char` |

A qualifier after the last bracket of a run applies to the whole run. One between two brackets, `int[3] const [4]`, is rejected, as the spec does not say whether it ends the run.

### A type definition cannot be `const` itself

| Written | |
|---|---|
| `type A = const int*;` | accepted: the pointer is not `const` |
| `type A = const int[];` | accepted: the slice is not `const` |
| `type A = const int;` | rejected |
| `type A = int* const;` | rejected |
| `type A = const int[3];` | rejected: an array has the qualifier of its elements |

`Types.read_type` gives the qualifier of the whole type. `Types.suffixes` keeps it through an array with a length and drops it at any other suffix. `Types.type_in_definition` reports it.

### Members and enumerators

A `Member` is a type and then `MemberDeclarator`s. Each is a name, a name and a width, or a width alone, as in `int x : 3, : 4;`.

A member needs a name, unless its type is the body of a `struct` or a `union` and nothing else. That is C23's anonymous member. The body of an `enum` or an `enum union` must not be empty.

## Declarations

### The first tokens say which kind it is

```
[[a]]  static  int  sum  ( int n )  { }
  |      |      |    |   |
  |      |      |    |   +- `(` or `<` here:  a function, FnDecl
  |      |      |    |      anything else:   variables, VarDecl
  |      |      |    +- name
  |      |      +- type
  |      +- specifiers
  +- attributes
```

The specifiers are `static`, `extern`, `constexpr`, `auto`, `thread_local`, `register`, `inline`, `_Noreturn` and `alignas(16)`, in any order. A function that ends in a `Block` is a definition.

Attributes can be before a declaration, a parameter, a member and a statement, after the name of an enumerator, and after the parameters of a function or of a function type, where they are in the `ParamList` or the `FnSuffix`. The parser reads any. `Attributes.check` (`lib/attributes`) goes through the finished tree and says which are known and mean something where they are.

A `.clm` and a `.clmi` have one grammar. A function with no body, a variable with no initializer and `type N;` all parse in both. A later phase says where each is allowed.

### `auto` can stand for the whole type

C23's `auto x = 1;` has no `Type`. Qualifiers and storage classes can be around the `auto` in any order. They are then tokens of the `VarDecl`, and `Var_decl.qualifiers` gives the qualifiers.

| Written | Read as |
|---|---|
| `const static auto x = 1;` | no `Type`: the `const` belongs to the `VarDecl` |
| `auto const int x = 1;` | the `Type` `const int`, after the storage class `auto` |
| `const auto* x = 1;` | an error: `const` starts a type, and `auto` is none |

Where the `const` goes depends on what comes after it. So `Lookahead.infers_type` looks as far as the name before anything is read.

### A function cannot be declared in a block

One that is written there is read as usual, with or without a body, and reported once (`Decl.function_in_block`). This is for a declaration that starts with a keyword, as `int g(int);`, and for a definition. `Node* find(Key);` in a block is an expression: a multiplication by the result of a call.

### C spellings of a declaration

Each is reported with the Clam spelling and then read on:

| Written | What to write |
|---|---|
| `char buf[16];` | `char[16] buf;` |
| `int (*f)(int);` | `int(int)* f;` |
| `int *p, *q;` | the `*` in the type, which every name in the declaration has |
| `struct foo { int x; };` | `type foo = struct { int x; };` |
| `struct foo;` | `struct m::foo` for a tag of a C header, or `foo` alone |
| `typedef unsigned long word;` | `type word = unsigned long;` |

`typedef` is skipped to its `;`, in a file and in a block. The help has the definition to write when it is a plain type and a name on one line.

What to write for brackets after a name depends on what is declared. `Types.declared_name` is told that (`Grammar_intf.declaring`), and `Types.c_array_declarator` picks the help:

| Declared | Written | Help |
|---|---|---|
| a variable | `int a[] = { 1, 2 };` | `int[*] a`, which takes its length from the initializer |
| a parameter | `int xs[]` | `int[] xs`, a slice, or `int* xs`, the pointer that C makes of it |
| a member | `char data[];` | none: a flexible array member is not supported yet |
| a type | `type A[3] = int;` | write the brackets after the `=`, as there is no type before the name |

## Statements

### A block holds declarations and statements

`Stmt.block_item` reads attributes and then one of the two. A keyword shows which. A name starts a label if a `:` follows, and otherwise a declaration or an expression statement (see "Looking ahead").

The body of an `if`, an `else`, a loop, a `defer` or a label must be a statement. `Stmt.statement` reads a block item there too, and reports a declaration, as C23 allows none without a block.

### Conditions can declare a variable

What is in the parentheses of `if`, `switch` and `while` is a `CondHeader`. It is C2y's selection header:

| Written | In the `CondHeader` |
|---|---|
| `if (n > 0) g();` | an expression |
| `if (T*? p = g()) h();` | a `VarDecl` with no `;`. It is one variable, and must have an initializer |
| `if (int n = f(); n > 0) g();` | a `VarDecl` that ends in `;`, then an expression |

`while (int c = next(); c != end) g();` is the same. The `while` of a `do` reads the same header, and then a declaration in it is reported (`Stmt.declaration_in_do_while`). That is done after the `)`, so that an error where the declaration ends is reported once.

### The first clause of a `for` is always a node

```
for (int i = 0; i < n; i++) g();       for (i = 0, j = 1; ; ) g();

ForHeader                              ForHeader
  '('                                    '('
  VarDecl       int i = 0;               ForList     i = 0, j = 1;
  EBinary       i < n                    ';'
  ';'                                    ')'
  ForList       i++
  ')'
```

- The first clause is a declaration, a `ForList` or an `EmptyStmt`, and holds its own `;`.
- Then come the condition, a `;`, and the step, which is a `ForList` with no `;`.
- A `ForList` holds expressions and `AssignStmt`s that have no `;`, with commas between them.

### A `switch` is a list of clauses

A clause is one or more labels and the items that they share, so no later phase has to look for where a case ends:

```
switch (s) { case 1: case 2: g(); default: }

SwitchStmt
  'switch'
  CondHeader            (s)
  '{'
  CaseClause
    CaseLabel           case 1:
    CaseLabel           case 2:
    ExprStmt            g();
  CaseClause
    CaseLabel 'default' ':'
  '}'
```

A label is attributes, then `case e:`, `default:`, or `case` with a `CasePattern`. A pattern is `.rect`, `.rect(r)` or `.rect(*r)`. No expression starts with a `.`, so one token decides.

`case` and `default` are read only directly in the braces of a `switch`. Reached as a block item they are somewhere else, and are reported. A block item before the first label is reported once.

### The other statements

| Written | Node | |
|---|---|---|
| `loop { g(); }` | `LoopStmt` | It must have braces |
| `outer: while (b) g();` | `LabeledStmt` | A label is only for a loop or a `switch`. On anything else it is reported, and what follows is read as a block item |
| `break outer;`, `continue;` | `BreakStmt`, `ContinueStmt` | The label is optional |
| `defer free(p);` | `DeferStmt` | The statement cannot have a label, as in the C defer specification |
| `[[fallthrough]];` | `AttrDecl` | So are any attributes with only a `;` after them |
| `goto out;`, `else g();` | `ErrorTree` | Reported with what to write for the `goto`, and that the `else` has no `if` |

## Modules

`Decl.declaration_list` reads the declarations of a file, of a module's body and of a module type. It is one grammar for all three, and what is allowed where is checked later. `Modules` reads what starts with `module` or `using`.

| Written | Node | What it holds |
|---|---|---|
| `module m { int x; }` | `ModuleDecl` | a `ModuleBody` |
| `module m : S { int x; }` | `ModuleDecl` | a `ModuleAscription`, then the body |
| `module m : S;` | `ModuleDecl` | a `ModuleAscription` and no more |
| `module m = a::b;` | `ModuleDecl` | `=` and a module expression |
| `module f(p : S) { int x; }` | `ModuleDecl` | `FunctorParams`, as it is a functor |
| `module f(p : S) : T;` | `ModuleDecl` | a functor without its body, which must have the `: T` |
| `module type A { type T; }` | `ModuleTypeDecl` | an `MtBody` |
| `module type A = S;` | `ModuleTypeDecl` | `=` and a module type |
| `using m::name;` | `UsingDecl` | a `Path` of two names or more |
| `using m::{a, b};` | `UsingDecl` | a `Path`, `::` and `UsingNames` |
| `using module m;` | `UsingDecl` | `module` and a `Path` |

A module type and a module expression each have a few forms:

| Module type | Node | Module expression | Node |
|---|---|---|---|
| `m::S` | `MtPath` | `a::b` | `MePath` |
| `S<K = int>` | `MtWith` | `f(a, b)` | `MeApply` |
| `{ type T; }` | `MtBody` | `#include "a"` | `EMacro` |
| | | `switch (n) { default: a; }` | `MeSwitch` |

An `MtWith` holds a `Path` and `TypeBindings`, with a `TypeBinding` for each `K = int`. An `MeApply` holds a `Path` and `ModuleArgs`, whose arguments are `Path`s.

### A module can be chosen with a `switch`

An `MeSwitch` holds `ModuleCase`s. Each is `case e:` or `default:`, one module expression and a `;`:

```
module os : OS = switch (target::os) { case 1: #include "a"; default: f(b); };

ModuleDecl
  'module'
  'os'
  ModuleAscription      : OS
  '='
  MeSwitch
    'switch'
    '('
    EPath               target::os
    ')'
    '{'
    ModuleCase
      'case'
      ELit '1'
      ':'
      EMacro            #include "a"
      ';'
    ModuleCase
      'default'
      ':'
      MeApply           f(b)
      ';'
    '}'
  ';'
```

### What is rejected in a module

Each has a named helper that builds its message:

| Written | Why |
|---|---|
| `module m;` | a module without its body needs a module type, `module m : S;`. `Modules` rejects that one where it is not allowed |
| `module f(p : S);` | a functor without its body needs a module type, as the grammar says |
| `module f(p : S) = g;` | a functor cannot be bound with `=` |
| `module m = { };` | a body has no `=` before it |
| `module m<T> { }` | a module has no type parameters |
| `module type S(p : X) { }` | a module type has no parameters |
| `module f() { }` | a functor has at least one parameter |
| `module m = f(1);` | an argument is a module path |
| `using name;` | the path needs a module before the name |
| `using m::*;` | `using module m;` does that |
| `using T = int;` | C++, for `type T = int;` |
| `using namespace m;` | C++, recognised as two names in a row |
| `module` or `using` in a function | reported, and then read as usual |

**OCaml's spellings** are recognised by their shape. `functor`, `with`, `sig` and `end` are ordinary names in Clam, so the names alone say nothing:

| Written | Recognised by |
|---|---|
| `module m = struct end;` | `struct` after the `=` |
| `module m = functor (p : S) -> struct end;` | a name, `(`, a name and `:` as a module expression |
| `module m : S with type t = int { }` | a name and `type` after a module type |
| `module p = a.b;` | a `.` between the names of a path |
| `module type S = sig end;` | nothing: it has no shape of its own, and gets the error for a missing `;` |

**A functor application without a name** is an error, and `Unnamed_application` has both kinds:

- An application as an argument, `f(g(x))`.
- An application in a path, `f(a)::T`. It is recognised after a functor's arguments, after a function suffix in a type, and after a call in an expression. `Lookahead.type_` takes it for a part of the type, as `name(args)::` is nothing else either. In a type and in an expression, all of it is in the error tree. So nobody looks for a type `f` or a type `a`, and the mistake is reported once.

## Macro invocations

### A string or a `(` after `#name` always belongs to it

An invocation is an `EMacro`: the name, then nothing, an `ELit` of one or more strings, or `MacroArgs`. Each argument is a type, an expression or both, as the operand of `sizeof` is.

```
#to_enum(int, x)             EMacro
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

| Where | Read as |
|---|---|
| in an expression | a primary, so `#embed("a")[0]` indexes it |
| at the start of a statement | the start of an expression statement |
| at the level of a file | a `MacroDecl`: the invocation and a `;` |

### An invocation used as a statement or a declaration needs its `;`

`#f(x);` is the same tree whether `#f` expands to a statement or to an expression. Without the rule, how `#f (x).y;` is read would depend on what `#f` is, and the parser does not know the built-in macros. In a file, a missing `;` is reported at the end of the invocation, with this rule as the message.

This is a judgement call to confirm with the language owner. The spec says that an invocation may appear wherever the kind of syntax that it expands to may, and shows none as a statement or a declaration.

### A directive of C is reported, and its line is skipped

`Directive` is the one place where the name of a macro is looked at. These are reported with what replaces them, wherever a macro can be and also among the members of a `struct`:

`#define` `#undef` `#if` `#ifdef` `#ifndef` `#elif` `#elifdef` `#elifndef` `#else` `#endif` `#pragma`

- A directive has no sign at its end, so the rest of its line is skipped, by the `line` of the tokens.
- Inside an expression the skip also stops before a `;`: in `y = #ifdef X + 1;` the `;` is read as usual.
- A directive that goes on after a backslash is skipped only to the end of its first line.
- `#line` is a macro of Clam. It is C's directive only when a number follows, which no expression allows.
- `#line "f.c"` is a valid form of an invocation. It is left to the phase that knows that `#line` takes no argument.
- `#name <` in a file, as in `#include <stdio.h>`, is reported as a C header name, and the line is skipped, up to a `;` if there is one. It is the same after `module m =`. A file is named by a string literal.

## Looking ahead

### A statement is a declaration when it begins as one

The grammar is context free: the parser never asks whether a name is a type. But it is not LR(1). The whole type comes before the declared name, so `T[4] buf;` and `xs[4] = 1;` differ only after the brackets, and any number of tokens can be in those.

The parser does not backtrack. `Lookahead` goes over the tokens first, and the parser then reads them once. So a statement is never read twice, and every error comes from that one reading.

A statement that starts with a name is a declaration when it begins with a type, then a name, then `=`, `;` or `,` (`SPEC.md`, section 3). `lib/parser/lookahead/lookahead.mli` has examples of both. One more is `a * b(c);`, which is an expression, as a `(` is after the name.

Two other beginnings are taken for declarations only to be reported as such (see "A function that lost a brace or its header").

Only the beginning decides. `a ? b = c : d;` begins with the type `a?`, the name `b` and `=`, so it is a declaration, and the `:` is an error with these notes:

```
error: expected `;`, found `:`
    = note: this is read as a declaration of `b` with type `a ?`
    = note: a conditional expression cannot have an assignment in it
```

`Decl.conditional_as_declaration` adds the notes. It does so when a declaration in a block has a type that starts with a name and ends with `?`, and a `:` is where it should end.

### What a scan accepts

`Lookahead.type_ st position` finds the type that starts at a position. It says where the type ends, and which shape it has (see "Type or expression"). A scan adds no event and reports nothing. It looks with `Machinery.kind_at`, which burns no fuel.

No type is scanned twice. In `(x * (x * (x * x)))` the scan at the first `(` goes up to the last `)`, and the parser asks again at each `(` inside. So `Lookahead.type_at` keeps its answer for each position (`Type_ahead`). Without that, the time would grow with the square of the depth.

It accepts what `Types.type_` reads without an error, and the two forms at the end of the list, which are reported:

```
qualifiers   specifier                   suffixes and qualifiers, any number
----------   -------------------------   ------------------------------------
const        a path: m::T                *   ?   [4]   []   [*]   (int a, U)
             with arguments: Vec<int>    const
             or what a keyword starts
```

- A type argument is a type or `auto`.
- The parentheses hold parameters: attributes, a type, and a name or none. `...` can only be last. Attributes can follow the `)`, as in `int(int)[[unsequenced]]*`.
- `(` before a `*` ends the type, as it starts C's declarator of a function pointer.
- `::` after the parentheses goes on with a path, `f(a)::T`. The parser reports it, as an application has to be given a name first.
- `??` is a second `?` after what can only be a type, as in `T*?? x;`. The parser reports it. `p ?? q` never starts a type.

### What a scan skips

Some things are skipped by their brackets alone, and not checked:

| What is skipped | |
|---|---|
| between `[` and `]` | An array length is an expression, and a scan reads none. It only looks for a `..` directly inside, which makes `xs[a..b]` a slice and no type |
| after `struct`, `union`, `enum` and `enum union` | A tag, the type that an enum is based on, and a body, each of which may be missing. Which of them may come together is for the parser |
| after `typeof`, `typeof_unqual`, `_Atomic` and `_BitInt` | The parentheses |
| `[[a, b(c)]]` | Attributes |

What starts with one of those keywords is a type whatever the scan finds, since no expression starts with one. The scan only has to find where such a type ends when it is a type argument or a parameter.

### A scan is linear in the tokens it looks at

`Machinery.make` finds the closing bracket of every opening bracket in one pass, before anything is parsed. `Machinery.closing` looks it up, so skipping brackets is one step however much is in them. Its doc says which bracket closes which.

Scans start at a statement, after a `(` and at an operand. No scan starts inside what another one looked at, only inside what it skipped. `lib/parser/test/nesting_test.ml` parses 20,000 levels of each form that never closes.

**A chain of casts is looked at once.** At the first `(T)` of `(T)(U)(V)x` the parser looks past all that follow it, and finds that the `x` makes it a cast. The same `x` makes `(U)` and `(V)` casts, so `Expr.paren_neutral` passes that on to the operand (`~shown:true`). At `(U)` the parser then only looks for the end of the type.

A type inside a type counts as a level of nesting, as in the parser. Past the limit there is no type, so a scan uses a bounded amount of stack.

### Every place that looks ahead

What starts with a token that only a type or a declaration can start with, as `int`, `const`, `struct`, `type` or `static`, is read as that. Only the last row is for those too. At the level of a file everything is a declaration.

| Where | Question | Function | Example |
|---|---|---|---|
| a block item that starts with a name | declaration? | `Lookahead.begins_declaration`, from `Stmt.name_item` | `T[4] buf;` |
| the first clause of a `for` | declaration? Attributes begin one too | the same, from `Decl.at_declaration` | `for (T i = 0; ; ) g();` |
| after the `(` of `if`, `switch` and `while`, also that of a `do` | declaration? | the same, from `Decl.header_declaration` | `if (T*? p = g()) h();` |
| an operand of `typeof`, `alignas`, `sizeof` or `alignof`, or a macro argument, that starts with a name | type, expression or both? | `Lookahead.type_before`, from `Types.name_operand` | `sizeof(f(x))` |
| `(` and a name, in an expression | cast, compound literal or parentheses? | `Lookahead.type_before`, from `Expr.paren_name` | `(T)x` |
| after those parentheses, at another `(` | is this a cast too? | `Lookahead.type_before`, from `Expr.shows_type` | `(T)(U)x` |
| `sizeof (` | is `(x)` the operand, or only its start? | `Lookahead.type_before`, from `Expr.parenthesised_start` | `sizeof (x)[0]` |
| `[[` directly inside a `switch` | does a label follow the attributes? | `Lookahead.attributes_end`, from `Stmt.at_case_label` | `[[a]] case 1:` |
| a declaration of variables or a function | is `auto` the whole type? | `Lookahead.infers_type`, from `Decl.typed_declaration` | `const auto x = 1;` |

Some of them need a few more words:

- **An operand.** It is a type or a `TypeOrExpr` only when what ends the operand follows the type. In `sizeof(a * b)` the type `a *` is followed by `b`, so it is an expression.
- **`(` and a name.** What only a type could be, `(T*)`, is a `Type`. What could be both, `(T)`, `(T[2])` or `(f(x))`, is a `TypeOrExpr` if it is a cast or the type of a compound literal (see "A cast is told by what follows the parentheses"), and otherwise an expression.
- **`sizeof (`.** C23 has `sizeof unary-expression` and `sizeof ( type-name )`, which differ only after the `)`. If the parentheses hold what could be both and a postfix operator follows, they are read as the start of an expression. Otherwise what is in them is read first, as any operand. A `{` or a postfix operator after them, as in `sizeof (T){ 0 }` and `sizeof (a + b)[0]`, then makes them its first node, with `open_before`.
- **`[[` in a `switch`.** A label ends the clause before it, and a statement goes into it. Both can have attributes.

## Type or expression

### A scan gives the shape of a type

In `sizeof(x)` the parser cannot know whether `x` is a type or a variable. `Lookahead.type_` says how much of the text could also be an expression, as a `shape`. `lookahead.mli` has a table of them:

- `Type_only` has something that no expression has: a qualifier, a keyword, type arguments, `*` with no operand after it, `?`, `[]`, `[*]` or a parameter such as `T x`.
- `Name_like` is a path, then `[e]` any number of times.
- `Call_like` is the same with `(a, b)` somewhere.
- `Operator_like` has an operator that waits for an operand, and gets one in parentheses: `a * (b)`, `a < b > (c)`. An argument can be one too: `f(a * b)`, which as a type has a parameter with the name `b`.

`type_or_expr` reads the operand by its shape:

| What the scan finds | Node | Operands |
|---|---|---|
| `Type_only` | a `Type` | `f(int)`, `f(T x)`, `f(T*)` |
| `Name_like` or `Call_like` | a `TypeOrExpr` | `x`, `f(x)` |
| `Operator_like` | an expression | `a * (b)`, `f(a * b)` |
| no type, or not up to the end of the operand | an expression | `f(1)`, `f(a + 1)` |

### The tree carries both readings

A `TypeOrExpr` is a `Path`, then `NeutralIndex` (`[e]`) and `NeutralArgs` (`(a, b)`). Each argument is a `TypeOrExpr` again. This is `sizeof(f(x, y[2]))`:

```
ESizeof
  'sizeof'
  '('
  TypeOrExpr                    as a type           as an expression
    Path 'f'                    returns an f        calls f
    NeutralArgs
      '('
      TypeOrExpr
        Path 'x'                takes an x          with x
      ','
      TypeOrExpr
        Path 'y'                and an array        and an element
        NeutralIndex            of 2 y              of y
          '['
          ELit '2'
          ']'
      ')'
  ')'
```

The AST gives it as `Operand_type_or_expr`. `Type_or_expr.as_type` reads it as the one and `Type_or_expr.as_expr` as the other. Name resolution picks one, as `DESIGN.md` says under "Parsing".

### Where both fit but no node has both, the expression wins

`sizeof(a * (b))` could be the size of a product, or of the function type `a*(b)`. `sizeof(a < b > (c))` could be two comparisons, or the type `a<b>(c)`. A `TypeOrExpr` has no operators, so one of the two has to be chosen without the names.

- It is the expression. All of these would be function types, which have no size and which nothing can be cast to.
- In C, `a * (b)` is a product where `a` is a variable, and C keeps its meaning.
- It is the same in parentheses and in a macro argument.

The type used to win. Then `return (x * (x * x));` was a type in parentheses, and an error. `lib/parser/test/parentheses_test.ml` writes random expressions with and without more parentheses than they need, and both have to give one tree.

A scan does not check the length of an array. So `sizeof(xs[0 0])` is a `TypeOrExpr` with the error inside it.

## Recovery

One mistake should give one message, and everything after it should still be read. The rules here decide what is reported, what is skipped and where the parser goes on.

In this program a `;` is missing:

```c
int twice(int a) {
    int b = a
    return b + b;
}
```

```
int b = a          1. `int b = a` is read, and `expect_semi` wants a `;`
         !         2. the next token, `return`, starts a line. So the `;`
                      was forgotten here, and that is reported
return b + b;      3. nothing is skipped, and this is read as usual

VarDecl            has no `;`
ReturnStmt         is complete
```

```
error: expected `;`, found `return`
    ┌─ main.clm:2:14
  2 │      int b = a
    │               ^ expected `;`
```

The pictures below have what is written on the left and what is read on the right. `!` is under the place of the error, and `~` goes on under what is put in an `ErrorTree` with it. Skipped tokens always stay in the tree.

Each rule is in one helper of `Machinery`, unless another module is named.

### What holds for every mistake

**Reporting reads nothing.** `expected` reports at the current token and leaves it there.

**A second error about the same tokens is dropped.** Each error is about a token or a range of tokens (`Machinery.reported`), and is compared with the last one. A missing piece that several rules notice is then reported once:

```
a = (b + ;
         !    the operand is missing: reported
         !    the `)` is missing: about the same token, so dropped
```

A missing `;` at the end of a line is about the token on the next line, though it is shown at the end of its own. So it too is dropped after another error at that token, and no step has to ask what has been reported.

**A node with a missing part keeps its kind.** A missing expression is an empty `ErrorTree`, so that later children keep their place. No postfix operator is applied to a missing operand. `lib/parser/parser.mli` shows the tree of `int sum = a + ;`.

**The layout is looked at only after an error.** Which line a token is on, and how far it is indented, then says what was meant. It never changes how a correct program is read.

**Skipping matches brackets.** `skip_to` and `skip_group` go over a bracket with what is in it. A closing bracket closes the nearest bracket of its kind that was skipped, and those left open inside it are given up:

```
int b = a 1 (x; y) 2;        the `;` in the parentheses does not end the skip
          !~~~~~~~~~

int b = a 1 (2               a keyword that starts a declaration or a
          !~~~~              statement ends an open parenthesis, so the
return b;                    `return` is read as usual
```

### A missing `;`

`expect_semi` reads the `;` that ends a declaration or a statement. If there is none, what is in its place decides:

| In place of the `;` | Then |
|---|---|
| a token that starts a line | reported at the end of the line before, and nothing is skipped |
| something on the same line | reported there and skipped, and a `;` after it is read |
| the `)` or `]` of a bracket that the statement is inside | reported, and left for that bracket (`at_enclosing_closer`) |
| a `}` that ends the block, or a keyword that starts a declaration or a statement | reported, and nothing is skipped |

The skip goes to a `;` or a `}`, to a keyword that starts a declaration or a statement, or to the end of the line (`skip_to_end`). The doc of `expect_semi` shows an example of each row but the last.

**A `}` in the middle of a line is a slip.** If its `{` is on an earlier line, the `}` is skipped with the rest (`at_stray_brace`). It is more likely a slip than the end of the block:

```
int f(int a) {
    a = 1 };                 AssignStmt, with ErrorTree '}' and the `;`
          !
    return a;                still in the function
}
```

### A missing name

**A keyword was meant as the name.** Where a member, a case or a binding is named, `expect_name` skips the keyword. The error has a help about backticks:

```
p.type = 1;                  AssignStmt, with ErrorTree 'type' in the EMember
  !~~~
```

It is left when it starts a line or has a name after it, as it then begins what comes next:

```
p.                           ExprStmt, with no name in the EMember
type T = int;                TypeDef
!
```

The same is done in these places, each with its own test for whether the keyword was meant as a name:

| Where | Written | Function |
|---|---|---|
| a name that is declared | `int for = 1;`, `type while = int;` | `Types.declared_name` |
| the name of a module | `module if { }` | `Modules.declared_name` |
| a label | `while: for (;;) g();`, `break while;` | `Stmt.keyword_label`, `Stmt.jump` |
| an operand | `x = default;` | `Expr.missing` |

**A variable with no name does not read an initializer.** What follows is skipped as something in the way of the `;`:

```
int = 3;                     VarDecl, with an empty Variable
    !~~                      and ErrorTree '=' '3'
```

### A missing bracket

**A missing closing bracket also points at the one it should close.** `bracketed` and `delimited` end with `expect_closing`. When the bracket is further on in the line, what is in the way is skipped up to it (`further_on_line`). The `-` is where the message points at the open bracket:

```
xs[0 0] = 1;                 EIndex, with ErrorTree '0' and the `]`
  -  !

x = (1 2;                    EParen with no `)`, as none is further on.
    -  !                     the `2` is then in the way of the `;`
```

**C's brackets after a name that are not closed** have the missing `]` as their one error. Only the length is read, and the C declarator is not reported, as there is no way yet to say what to write instead (`Types.array_declarator_brackets`):

```
int a[4;                     ErrorTree with '[' and 4, and then the `;`
     - !
```

**A condition or a `for` header that lost its `(`** is reported and then read, with its `)` if there is one (`unopened_condition`, `Stmt.for_header`). A `{` there is the body and not an expression:

```
if n > 0) return;            IfStmt, whose CondHeader has no '('
   !
```

**A `for` header that lost its `)`** does not take the body for a clause, as no clause starts with a `{` (`Stmt.clause_end`):

```
for (int i = 0; i < n; i++ { g(i); }
                           !            a ForHeader, and then the Block
```

### A mistake in a list

`delimited` reads a list in brackets, such as arguments and enumerators. The list of parameters has a loop of its own (`Types.param_items`), and so have attributes (`Attrs.attribute_list`), with the same rules for a missing comma.

| Written | What happens |
|---|---|
| `g(a 1, b);` | An element has no comma after it, and the next comma is further on in the line. `1` is skipped, and `b` is an argument (`skip_to_comma`) |
| `g(a; b);` | The same with the `)`: `; b` is skipped |
| `g(a`, and `h(b);` on the next line | Neither is further on in the line. The list ends, and `h(b);` is a statement |
| `g(%, b);` | What is no element is skipped, and the list goes on after the comma |
| `g(if, 1);` | A keyword in place of an element is skipped if the list goes on after it (`keyword_element`). Otherwise a keyword that starts a declaration or a statement ends the list |
| `g(], b);` | A closing bracket that closes nothing around it is skipped (`at_stray_closer`) |
| `g(a, );` | An argument was expected at the `)` (`element_after_comma`, also for parameters). Enumerators and braced initializers may end in a comma, as in C23 |
| `type V = Vec<int;` | In `<` and `>` a missing `>` is more likely than a missing comma, so the list ends at once |

**A line that holds no element is skipped whole.** If neither a comma nor the closing bracket is further on in it, the rest of the line is no element either (`skip_rest_of_line`). The list goes on with the next line:

```
int[] xs = {
    1,                       an element
    % % %                    one error for the three
    !~~~~
    2,                       an element
};
```

### Something that starts nothing

`skip_unexpected` reports a token that no declaration, statement or member can start with. It puts the token in an `ErrorTree`, with what is in its braces or with the rest of the line up to its `;`:

```
int f(int a) {
    % 1 2;                   ErrorTree '%' '1' '2' ';'
    !~~~~~
    return a;                ReturnStmt
}
```

Among declarations, a run of them is reported once (`Decl.declaration_list`):

```
int x;                       VarDecl
% % 1;                       ErrorTree, reported
!~~~~~
) 3;                         ErrorTree, more of the same: no message
int y;                       VarDecl
```

A `}` that closes nothing in a file is reported the same way, and the declarations go on after it (`Parser.file`).

### A function that lost a brace or its header

One such mistake could make an error of every line after it. The indentation shows what was meant.

**Without its `{`** (`Decl.function_end`): after a header with no `;` and no `{`, a statement keyword or a line that is indented past the function starts the body. It is read as a `Block` with no `{`, through its `}`. `machinery.mli` has an example, under "Layout".

**Without its header or its `{`** (`Decl.declaration_list`, `Stmt.lost_statements`): a statement among declarations is taken for the rest of a function. It is read as block items for as long as they are indented past the declarations around them, and then its `}`.

```
int g();                     FnDecl
    return 1;                ErrorTree
    !                          ReturnStmt
}                              '}'
int h();                     FnDecl
```

**Without its `}`**: every function after it is then in a block. Each is one error, and is read as a function (`Lookahead.begins_declaration`).

```
void f() {                   FnDecl
    g();                       ExprStmt
T h(U x) {                     FnDecl: a function inside a function
  !
    return x;
}
                             expected `}`, at the end of the file
```

`T h(U x) { }` begins like no expression. Neither does `T xs[3];`, two names in a row and then `[`, which is C's declarator of an array. Both are taken for declarations, so that they are reported as what they are.

### A `switch` that lost a brace

| Mistake | What is read |
|---|---|
| no `{` after `switch (n)`, but a label | the cases and a `}` (`Stmt.unbraced_switch_body`, `Modules.unbraced_cases`) |
| a `case` that is not directly in a `switch` | it and the clauses after it, reported once (`Stmt.misplaced_label`) |
| a statement before the first label | all up to the label, reported once (`Stmt.unlabeled_items`) |
| no `}` after the cases of a module `switch` | the cases end at a keyword that starts a declaration and a line (`Modules.cases_end`) |
| a case of a module `switch` with no module expression | skipped to the next `case`, `default` or `}` (`Modules.not_a_module`) |
| something before the first case of a module `switch` | the same (`Modules.outside_case`) |
| two labels on one case of a module `switch` | the second is reported, and is a case of its own (`Modules.stacked_module_case`) |

```
switch (n)                   SwitchStmt, with no '{'
    case 1: g();               CaseClause
    !
    case 2: h();               CaseClause
}                              '}'
```

### A `struct` that lost its `}`

The members end at a keyword that starts a declaration or a statement: the `}` is taken to be missing (`Types.members_end`). `static_assert` is the exception, as it can be a member.

A storage class such as `static` is not so clear, and the layout decides. On the line of the member before it, or at the start of a line no further left than the first member, it is reported as a storage class on a member, and the member is read. Further left, it ends the struct:

```
type S = struct {
    int x;                   Member
    static int y;            Member: it cannot be `static`
    !~~~~~
static int z;                VarDecl: a `}` was expected before it
!
```

### Something small that is missing or too much

| Written | What happens |
|---|---|
| `type T int;`, `module m a;` | The `=` is reported, and what follows is read as if it were there |
| `y = a ? b;` | The `:` is reported and nothing is skipped (`expect`) |
| `loop g();` | One error, then skipped to the end of the statement (`Stmt.loop`) |
| `#define N 1` | The rest of the line is skipped (`Directive`) |

The spellings of C, C++ and OCaml in the sections above are each reported and read on from too.

### How the rules were found

`test/fuzz/fuzz.exe` parses each file that it is given many times, with one change at a time. The file is cut short at each token, and each token is left out, written twice, or swapped with the next. It also renders every diagnostic.

```
dune exec --root . test/fuzz/fuzz.exe -- --cascades 3 FILE
```

With `--cascades N` it prints the changes that add N or more diagnostics, which is one mistake reported several times. It is not a part of `dune runtest`.

Grace, which draws the messages, fails an assertion when it has to draw two labels with nothing between them. In `g(;` the `;` and the open bracket that the message points at touch. `Report.render` then gives the second one as a note.

## Nesting is limited to 4096 levels

A rule that contains itself calls itself once for each level. `Machinery.nested` counts the levels, around the rules that do:

- `Expr.unary`, the middle and the right operand of `?:`, and the right operand of `??`
- `Types.type_` and `Types.type_or_expr_node`
- `Stmt.block_item`. An `else if` chain counts a level for each `if`, as the tree nests that way
- `Decl.declaration`
- `Modules.module_expr`

Past the limit it reports `nesting limit reached`, once until the level above the deepest is left. The operands beside the one that is too deep are as deep, and that is one mistake.

What is there is then skipped: an element (`skip_element`), or a whole statement or declaration (`skip_unreported`). An element also ends at a `:`, unless a `?` that was skipped is waiting for it. So the `?:` around it still finds its `:`.

OCaml 5 grows its stack on the heap. Before there was a limit, three million nested parentheses parsed without an overflow. The limit is there so that this does not depend on the size of the stack, and so that later phases get a tree of bounded depth. Not all that passes it compiles: clang reads at most 2048 brackets in one another in the C, and [what needs more is an error](backend.md#clangs-warnings-are-shown-in-the-module).

## The AST is a set of views over the tree

A view is the node itself, with its kind in its type. `'k Ast.node` is a `Cst.Node.t` with a phantom tag, so a `return` is not taken for an `if`. `lib/ast/ast.mli` shows a program and its views.

```
        a Cst.Node.t, of any kind
                |
         Cast.category                 every kind, in one exhaustive match
                |
   decl  specifier  suffix  expr  stmt             the casts, built on it
                |
   Ast.Fn_decl.name, Ast.Expr_binary.lhs           the views find the parts
```

- An accessor finds a child by its kind and by the tokens around it.
- It returns an option or a list. A broken tree gives `None` and never an exception.
- `Ast.ty` is the one type that is not a view. `Type.structure` computes it from a `Type` node.

`Ast` is the one public module of the library, and its interface is `Ast_intf.S`. The code is in the modules that it includes: `Cast`, then `Decl_views`, `Module_views`, `Type_views`, `Stmt_views` and `Expr_views`. Each of these five is sealed by its part of `Ast_intf.S`. `Children`, which they use to find the parts, is not exported.

## What is left to later phases

The parser accepts what only a later phase can tell:

- **A variable-length array.** `int[n] xs;` parses, as the length of an array is an expression, and whether it is constant is known once names are resolved (`variable_length_array.clm`). `Check` accepts a name of a constant there, and reports any other.
- **A flexible array member.** It has no spelling here. `char data[];` is C's declarator and is reported as not supported yet. `char[] data;` is a member that is a slice.

## Adding a construct

`loop { }` is a small one to follow. These are its places, from the text to the tree:

1. **Token.** `lib/token/token_intf.ml` has the kind `Loop`. `lib/token/token.ml` has its spelling, its class and the list `keywords`. The compiler does not notice one that is missing from the list.
2. **Node.** `lib/cst/green.ml` has `LoopStmt`, and `lib/cst/dump.ml` its name.
3. **Grammar.** `Stmt.keyword_item` sends the keyword to `Stmt.loop`, which reads the node. Read what must be there with `expect`, `bracketed`, `delimited` and `expect_semi`, which recover by the rules above.
4. **Sets of tokens.** `Stmt.statement_only_first` and `Machinery.recovery_keyword` have the keyword. `Stmt.loop_or_switch` has it too, as a loop can have a label. What starts an expression goes into `Machinery.expr_first`. These sets have a `_` arm, so the compiler does not remind you.
5. **Looking ahead.** `loop` needs nothing here. `Lookahead` has to accept each new form of a type that `Types` reads.
6. **View.** `lib/ast/ast_intf.ml` has the type `loop_stmt`, the constructor `Stmt_loop` and the module `Loop_stmt`. `Cast.category` classifies the node, and `lib/ast/stmt_views.ml` finds its parts.
7. **Later phases.** `lib/resolve/resolve.ml` and `lib/check/statement.ml` match on `Stmt_loop`.
8. **Cases.** `test/cases/syntax` gets programs that are accepted, and one for every new diagnostic.
9. **The other grammar.** `editors/tree-sitter-clam` changes on the same branch, and its `test/accept.sh` must pass.

Then run the fuzzer with `--cascades` over the new cases.

## Judgement calls

Each is a choice that the documents do not make, to confirm with the language owner. The test "judgement calls" in `lib/parser/test/parser_test.ml` pins those with no case named.

**Accepted:**

| Written | What happens | Case |
|---|---|---|
| `a ? b : c = d;`, `a + b = c;` | assignment statements. Whether the left side can be assigned to is for a later phase | |
| `x = (T)-1;`, and the same with `(T)(x)`, `(T)*p` and `(T)&y` | they keep their meaning as C expressions: a subtraction, a call, a multiplication and a bitwise and | |
| `#f(a < b > (c));`, `sizeof(a * (b))` | where an operand of `sizeof` or a macro argument reads as both and no node has both, the expression is kept: the type would be a function type | `run/parentheses_around_a_product` |
| `sizeof(f(x))` | both readings are kept. An early list of the forms had `R(P)` as only a type, but `SPEC.md` says that names settle whether an operand is a type or an expression, and `AGENTS.md` that the tree then carries both | |
| `int() const k;` | a qualifier may follow any suffix | |
| `Vec<auto> v;` | where `auto` may be a type argument is for a later phase | |
| `x = (T){ 1 };` | the AST gives the type as it was read, a `Type` or a `TypeOrExpr`. Only a type is meaningful there | |
| `[[a,]] int y;` | an attribute list keeps C23's empty entries. Every other list rejects a trailing comma, but for enumerators and braced initializers | `list_trailing_comma.clm`, `trailing_comma_allowed.clm` |

**Rejected:**

| Written | What happens | Case |
|---|---|---|
| `int f(char* s, ...);` | not supported yet, also without a body | `function_variadic_not_supported.clm` |
| `i = 0, j = 0;` | one error, for the comma | `comma_operator.clm` |
| `#f(x)` with no `;` | an error, as a statement and as a declaration | `macro_statement_missing_semicolon.clm`, `macro_declaration_missing_semicolon.clm` |
| `const struct { int z; };` as a member | it needs a name. The type of an anonymous member starts with `struct` or `union` and ends with its body | `member_without_name.clm` |
| `struct foo;` | one error, for C's forward declaration. `Types.type_kind` says that the type had such a tag, and then no name is expected before the `;` | `c_tag_forward_declaration.clm`, `c_tag_without_name.clm` |
| `module type S = sig end;` | it gets no message of its own | `module_type_ocaml_sig.clm` |
| `do { } while (a ? b = c : d);` | the parentheses are read as those of `if`, and a declaration there is reported, though `SPEC.md` gives an expression there | `do_while_declaration.clm` |
| `T xs[3];` and `T f(U x) { }` in a block | read as declarations, to be reported as C's declarator and as a function in a block. Neither is an expression, so no program changes its meaning | `block_c_array_declarator.clm`, `function_in_block.clm` |
| `Vec<int v;` and `Vec<T>[] = e;` in a block | reported as what the beginning makes them. They do not begin with a type and then a name, so they are expressions | `declaration_begun_then_broken.clm` |
| `int f(void);` | one error, as `()` already says that there are no parameters | `void_parameter_list.clm` |
| `enum { SIZE = 16 };` | one error, which says how to write the constant or the type | `enum_alone.clm` |
| `static int y;` as a member | reported. Whether the member is read after it goes by the layout | `member_storage_class.clm` |
| `x = a ## b;` | two errors. The lexer reports `##` and drops it, and the parser then sees `a b` | `token_paste.clm` |
| `#  define A 1` | two errors, for the space and for the directive | `hash_spaced_from_name.clm` |

**In a message**, a raw identifier that holds no name keeps its text as written. An unterminated one that starts with a name keeps the name (`raw_identifier_empty_in_message.clm`).

**At the end of the file**, looking past the last token sees it again, with `Machinery.nth` and with `kind_at`. The parser itself never moves past that token.

## Not done

- Attributes after a type or a name, as in `int x [[a]];`. It is one function to replace. For now the `[[a]]` is reported as C's brackets after a name.

## Where to look

In this order:

1. `lib/parser/parser.mli`: a program with a mistake, and its tree.
2. `lib/cst/green.ml`: every kind of node, with an example of each. A green node is `{ kind; children }`, and a child is a token or a tree.
3. `lib/parser/machinery/machinery.mli`: the tools of the grammar, which are the cursor over the tokens, events, errors, FIRST and recovery sets, skipping and `delimited`. It knows no grammar but `path`.
4. `lib/parser/lookahead/lookahead.mli`: where a type ends, and whether a statement is a declaration.
5. `lib/parser/grammar_intf.ml`: the parts of the grammar, and what each offers the others.
6. `stmt.ml`, `decl.ml`, `types.ml`, `expr.ml` and `modules.ml`: those parts. They need each other, so each is a functor over the signatures of the others, and `parser.ml` ties them with `module rec`.
7. `attrs.mli`, `directive.mli` and `unnamed_application.mli`: plain modules for what several parts share.

`machinery` and `lookahead` are libraries of their own. Around the parser:

- `lib/cst` is the tree. `Node` is a green node with its parent, and `Dump` prints a tree for tests. `Tokens.of_tree` gives its tokens in order, and `Tokens.lossless` says whether it holds every token that it was parsed from.
- `lib/ast` has the views.
- `lib/stdx` has what the project adds to the standard modules, such as `List.fold`, `Option.and_then`, `String.take`, `String.drop`, `String.slice` and `Sys.args`. The `dune` file of every library opens it.
- `lib/parser/test` prints the trees and messages of small programs, and `test/cases/syntax` has programs with their messages.
