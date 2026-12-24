# Handoff: C6 lexer, parser and AST

## Goal

Implement, in OCaml, the front end of the C6 compiler up to a typed AST: a lexer, a parser that builds a lossless CST with error recovery, and AST views over that CST. Name resolution is the next task and is not part of this one, but the tree must leave it possible (see "Type or expression").

The architecture is not yours to design. It is the one in `~/dream`, an earlier compiler by the same author, and this task is to carry it over and write C6's grammar into it.

## Read first

- `AGENTS.md`: how code, tests and process work in this repo.
- `SPEC.md`: the language as a delta against C23. Sections 1 to 6, 8 and 10 hold the grammar. Where it is silent, C23 (ISO/IEC 9899:2024) applies.
- `DESIGN.md`: decisions and rationale. If the two disagree, `DESIGN.md` is right and `SPEC.md` has a bug.
- `~/dream/docs/architecture.md`, section "Parser": how the parser and the two-layer tree work, and why.
- `examples/wordcount/`: a sample program. It predates several decisions; treat a mismatch with the spec as a finding to report, not as a spec.

`~/dream` is read-only for this task. Read its main checkout, not the worktrees under `~/dream/.claude/`.

## What to take from `~/dream`

| From | Do | Notes |
|---|---|---|
| `dune-project`, `dune`, `flake.nix`, `.envrc` | Adapt | Name the project `c6`. Keep OCaml >= 5.2 (the parser uses `Dynarray`), dune 3.16, `ppx_expect`, `ocamlformat`, `ocaml-lsp`. Drop everything about wasm, ninja, menhir, cmdliner, linol, eio, grace and `DREAM_*`. `.gitignore` and `.ocamlformat` are already here. |
| `lib/source` (`Span`, `Diagnostic`, `File`) | Copy | Use as it is. |
| `lib/token` (`token_intf.ml`, `token.ml`, `token.mli`) | Adapt | Keep the `_intf` pattern, `keyword`, `spelling` and the raw-identifier helpers (C6 has backtick identifiers too). Replace the token kinds. Drop the layout tokens (`Open`, `Sep`, `Close`, `Dotchain`) and `first_on_line`. |
| `lib/lexer` (`scan.mll`, `lexer.ml`) | Adapt | Keep the shape: an ocamllex scanner with a small state record for diagnostics and comment spans, and `Lexer.run : string -> result`. Comments are skipped and their spans recorded; they are not tokens. Rewrite the rules for C6. |
| `lib/layout` | Don't take | C6 has no indentation rules. |
| `lib/cst` (`green.ml`, `node.ml`, `node.mli`, `dump.ml`, `cst.ml`) | Copy, then replace `Green.kind` | The green tree, the red nodes and the dump are language independent. Only the list of kinds and `Dump.kind_name` change. |
| `lib/parser/parser.ml`, roughly lines 1 to 620 | Copy the machinery | The event list (`Open`, `Close`, `Advance`, `Attach`), marks (`open_`, `open_before`, `close`, `leaf`), `build`, the fuel counter and `Stuck`, `error` and `expected`, `eat` and `expect`, FIRST and recovery sets, `delimited`, `junk`. Everything after that is Dream's grammar: read it for style, then write C6's. |
| `lib/parser/grammar` (the Menhir cross-check) | Don't take | C6's declaration-or-expression rule is not LR(1). Say in your report whether a cross-check looks feasible later. |
| `lib/ast` (`view.ml`, `view.mli`, `ast_intf.ml`, `ast.ml`) | Copy the pattern | `'k View.t` is a private `Cst.Node.t` with a phantom tag. `Ast_intf.Types` declares one tagged node type per construct and the sums (`item`, `ty`, `expr`, ...). `ast.ml` has one module per construct whose accessors return options or lists, so broken code never raises. Write C6's constructs in that pattern. |
| `lib/lexer/test`, `lib/parser/test`, `lib/ast/test` | Copy the helpers | ppx_expect inline tests. The lexer test prints tokens; the parser test prints the CST dump, checks the tree holds every token (`LOSSY: tokens missing`), and prints every rendered diagnostic; the AST test prints an s-expression built only through the AST accessors. |
| `lib/report`, `bin/`, `test/cases` and its generator | Not in this task | Tests here are expect tests only. |

Keep each library small, with the dependency order `source`, `token`, `lexer`, `cst`, `parser`, `ast`.

## What C6 needs that Dream's parser does not have

- **A backtracking API.** The grammar is context free but not LR(1): "a statement that can parse as a declaration is a declaration" needs unbounded lookahead, because the whole type comes before the name (`T[4] buf;`, `Vec<int> v;`, `R(int)* p;`). Add backtracking to the parser machinery as a small, named API: a checkpoint that saves the token position, the length of the event list, the diagnostics and the fuel; a rollback that restores them; and a wrapper such as `attempt st f` that runs `f` and rolls back unless it succeeds. A rolled-back attempt must leave no events and no diagnostics behind. Use it for the declaration-or-expression choice (try the declaration; if it does not reach a declared name followed by `=`, `;`, `,` or `(`, roll back and parse an expression) and for "Type or expression" below. It stays in the parser as a general tool, but every use is a place the grammar is not predictive, so list each one in `docs/internals/parser.md` with the reason.
- **Splitting `>>`.** In `Vec<Vec<int>>` the `>>` closes two lists. Have the lexer emit `>` as single tokens, each recording whether it directly follows the previous token, and let the expression parser join adjacent ones into `>>`, `>=` and `>>=`. This is what rust-analyzer does. The same applies to nothing else.
- **Two file kinds.** `.c6` and `.c6i` share one grammar. Parse both with the same entry point and accept the union (a function or functor with no body, a variable with no initializer); which forms are legal where is checked later.
- **No layout.** There is no pass between the lexer and the parser.

## Type or expression

The operand of `sizeof` and `typeof`, and each macro argument, is a type or an expression, and the parser must not ask whether a name is a type. Most operands are only one or the other: `T*`, `T?`, `T[]`, `const T`, `unsigned long`, `struct m::t`, `Vec<int>` and `R(P)` are types; anything with an operator or a literal is an expression. A bare name, a path, and `name[expr]` are both. For those, emit one neutral node kind that the AST can view either way, and leave the choice to name resolution. Do not guess, and do not use capitalisation.

## Where C habits will mislead you

- There are no declarators. A declaration is a whole type, then names: `int* a, b;` is two `int*`. A declared name is never parenthesised, so `T (x);` is a call.
- Type suffixes are postfix and read left to right (`Node*?`, `void(Event* ev)*[]`), except that a run of adjacent brackets is in C order: `int[3][4]` is 3 arrays of 4, `int[][3]` is a slice of `int[3]`. The CST can keep the suffixes in source order; the AST accessors must give the type's structure. `T[*]` takes its length from the initializer.
- `const` is placed as in C, including after a suffix: `char* const`.
- A function type is `R(P1, P2)`; a function pointer is `R(P1, P2)*`. Parameter names in it are optional.
- `T * x;`, `foo(a, b) * c;` and `a < b > c;` are declarations.
- No cast syntax, no `as` operator, no `->`, no comma operator, no `goto`, no `typedef`, no tags in native code. Conversion is the macro `#as(T, x)`.
- `.` is member access and method call. `::` is for paths and for explicit type arguments in expressions, `f::<int, auto>(x)`. In an expression, `<` after a name is always less-than.
- `switch` is structured: `case` and `default` sit only directly inside the braces, each case body is a block, labels can be stacked, and `fallthrough;` is a statement. A `case` label holds an expression; `case rect(r):` and `case rect(*r):` are parsed as expressions and given meaning later.
- A label names only a loop or a `switch`. `break L;` and `continue L;` exist.
- `if` and `switch` take C2y declaration forms: `if (int n = f(); n > 0)` and `if (T*? p = g())`.
- A braced initializer is an expression wherever one is allowed, not only after `=`: `return { .x = 1 };`, `f({ 1, 2, 3 })`. At the start of a statement `{` is a block. `(T){ ... }` is still a compound literal: a `{` directly after a parenthesised type-or-expression in operand position starts one.
- Slicing is `xs[a..b]` with either bound optional. `..` exists only there. `1..2` lexes as `1`, `..`, `2`.
- `?.` is a token unless a digit follows, so `a?.5:b` keeps its C meaning.
- `#name` is one token, with no space, and `#` may be followed by a keyword so that `#if` lexes. An invocation is `#name`, `#name "string"` or `#name(args)`. Invocations appear as expressions, statements, declarations and module expressions. The parser does not know the built-in macros by name, except to give the removed directives their error.
- A name in backticks is an identifier, never a keyword.
- String literals: `"..."`, `c"..."`, and the C23 prefixes. `c` combined with another prefix is not decided; reject it.
- C tags need a keyword and a module path: `struct libc::stat`.
- Modules, module types and functors have their own grammar (section 6): `module m : S { ... }`, `module f(p : S) : T<K = p::Key> { ... }`, `module m = f(a);`, `module type S { ... }`, and `module os : OS = switch (target::os) { ... };` (section 10).

## Errors that name a replacement

Each of these is recognised and reported with a message that names what to write: `typedef` (`type`), `goto` (labeled `break` and `continue`, `defer`), `as` (`#as`), `->` (`.`), `[[fallthrough]]` (`fallthrough;`), a parenthesised cast (`#as`), and `#define`, `#if`, `#ifdef`, `#ifndef`, `#elif`, `#else`, `#endif`, `#undef`, `#pragma`.

## Rejected for now

`_Atomic`, `_Generic`, `_BitInt`, variadic function definitions, flexible array members, variable-length arrays, the comma operator. Lex their keywords so the error can say "not supported yet". Bit-fields, `volatile`, `restrict` and `alignas` are kept as in C23.

## Order of work

Build a thin slice end to end before widening any layer, and commit at each step:

1. Build setup: `nix develop -c dune build` and `dune runtest` pass on an empty project.
2. `source`, `token`, `lexer`, with lexer tests for every token rule in `SPEC.md` section 1.
3. `cst` and the parser machinery, then one function with a `return` of an integer, through to an AST test.
4. Types, then declarations, then expressions, then statements, then modules, then macro invocations.
5. Recovery: a file with several mistakes reports each one, and the parser never raises `Stuck` on any test input.

## Tests

- ppx_expect tests beside each library, as in `~/dream`. Review golden output by eye before promoting.
- Every construct in the grammar gets a parser test and an AST test.
- Every error above gets a test, and so does every rule in "Where C habits will mislead you". Most tests of a rule are inputs that must be rejected.
- `examples/wordcount` parses, or the report says exactly where it does not and why.
- `dune runtest` finishes in under 30 seconds.

## Rules for this task

- Work in a worktree on your own branch, `.claude/worktrees/parser`, branched from `design-draft`. Commit as you go, one change per commit. Do not push or open a pull request.
- Do not edit `DESIGN.md` or `SPEC.md`. If the spec is ambiguous, contradicts itself, or cannot be parsed as written, do not pick an answer: report it with the section and an example, and reject the construct meanwhile.
- Anything marked **Unspecified** in `SPEC.md` is undecided. Reject it or report it.
- Do not modify anything under `~/dream`.
- Write `docs/internals/lexer.md` and `docs/internals/parser.md` as you go: a short account of how each works, with a small example, as `AGENTS.md` asks.

## Report back

- What parses, with the tests that show it, and the output of the last `dune runtest`.
- What you copied from `~/dream` unchanged, what you adapted, and what you wrote new.
- Every place the spec was unclear or wrong, with section and example.
- Every place `examples/wordcount` does not match the spec.
- Whether a Menhir cross-check of the grammar looks feasible.
