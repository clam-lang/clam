# Notes for agents

Clam is a successor to C23 with an OCaml-style module system. The compiler is written in OCaml. `DESIGN.md` holds the decisions and their rationale and is the source of truth. `SPEC.md` is the language as a delta against C23; where the two disagree, `SPEC.md` has a bug. Where both are silent, the default is C23 for the core language and OCaml for the module system, and where C23 is unclear or leaves a choice, what clang does. On C code, Clam may be stricter than C23 and clang, and never more lenient. `examples/` holds sample programs, which can lag behind the documents.

## Language decisions

- Language decisions belong to the user. Ask, with options and a recommendation, one question at a time, and record the answer in `DESIGN.md` and then `SPEC.md`.
- Every decision in `DESIGN.md` comes with examples and its rationale: what is accepted, what is rejected and with which error, why, and which alternative was not taken.
- Every code example has its full context, in documents, reviews and pull requests. It shows the declaration of each name that it uses, and each file that it includes under the file's name, so that a reader can copy it and compile it. No `...` in the place of code. If two examples need the same declarations, repeat them. Compile the examples, as far as the compiler can.
- Annotate the key points of a code example with short comments in it, in documents, reviews and pull requests: the line that the text is about, what is accepted, what is an error and which one, what a value or a type is there, and what differs from the line above. A reader who sees only the snippet should know where to look and why. Leave the other lines without a comment.

  ```c
  module type Any { type Key; }

  module holds(elem : Any) {
      type Box = struct { elem::Key key; };

      int calls = 0;
  }

  module ints {
      type Key = int;
  }

  module a = holds(ints);
  module b = holds(ints); // the same functor and argument as `a`

  a::Box same(b::Box box) {
      return box; // fine: `a::Box` and `b::Box` are one type
  }

  int* counter() {
      return &a::calls; // the variable of `a`: `b::calls` is another
  }
  ```
- A point marked **Unspecified** in `SPEC.md` is undecided. Never fill one in by guessing. In the compiler, reject the construct with a diagnostic that says it is not decided.
- C text keeps its C meaning or is rejected. It never silently means something else.
- Code that is legitimate but pointless is a warning, not an error (`DESIGN.md`, "Errors and warnings"). A new check on such code follows this without asking.
- Don't ask what C23, OCaml or clang already answers. Apply it, record it, and say that you did.

## Build and test

- `nix develop -c dune build @all`, `nix develop -c dune runtest`, then `dune promote` to accept new expect output, and `dune fmt`. Format Clam with `clam-fmt FILE`: `dune runtest` fails on a file that is not formatted, unless its first line is `// clam-fmt: off, as` and the reason. Plain `dune build` builds the installed executables and the index below.
- `nix develop -c dune build` also builds the index that `ocamllsp` needs to find references across files; `@all` doesn't. Add `--watch` to keep it up to date. Each worktree needs its own, and the editor there has to be started with `DUNE_ROOT` set to the worktree's path, or `ocamllsp` takes the main checkout for the root.
- Keep `dune runtest` as fast as you can. It has no fixed limit, as it grows with the number of tests, but a change that makes it much slower than its new tests explain is a bug to find and fix. Run it with a timeout of a few minutes.
- On Linux, start whatever runs the compiler with `choom -n 1000 --`: builds, tests, `clamc`, `clam-lsp`, and scripts that call them, as in `choom -n 1000 -- nix develop -c dune runtest`. If the memory runs out, the kernel then stops that program first, and not the desktop or the session. All that the command starts has the score too.
- With `CFLAGS='-fsanitize=address,undefined -fsanitize-address-use-after-scope' ASAN_OPTIONS=detect_leaks=0`, `dune runtest` runs the tests with the address and undefined behaviour sanitizers, on Linux. It is how CI runs them. `clam` gives `CFLAGS` to `clang`, and a test that compiles C declares `(env_var CFLAGS)`, so dune runs it again when `CFLAGS` changes.
- New files must be `git add`ed before the flake sees them.

## Code

- Every module gets an `.mli`, except modules that only define datatypes, `_intf` modules, generated lexers, tests and executables.
- Don't write a large type twice. Put the types in `foo_intf.ml` as `module Types = struct ... end` plus `module type S = sig include module type of struct include Types end ... end`; then `foo.mli` is `include Foo_intf.S` and `foo.ml` starts with `include Foo_intf.Types`. Types of a line or two can just be repeated in the `.mli`.
- Each library under `lib/` is small and does one thing: `source`, `token`, `lexer`, `cst`, `parser`, `ast`, `resolve`, and so on.
- **Hard constraint:** only `mono` can look at the implementation of another module. For every phase before it, compiling a module depends only on its own `.clm` and `.clmi` and the interfaces of the modules it includes. What `mono` needs from another module, such as the body of a generic function, went through those phases as a part of that module. Don't make a phase depend on the program's root.
- Phases are pure: they take values and return a result plus diagnostics, and never raise on bad user input. Only the driver does I/O.
- The lexer and parser don't share state.
- The parser builds a lossless CST. The AST is typed views over CST nodes, and accessors return options or lists so broken code never raises.
- The grammar is context free (`DESIGN.md`, "Parsing"). The parser never asks whether a name is a type. Where the spec says name resolution decides, the tree carries both readings.
- **Names are precise.** A name says exactly what the thing does or is, and is clear where it is used without its comment. Name a function for its effect, not for where it is used: `drop_outer_restrict`, not `value` or `read_type`. Short is fine where the module, the arguments or the type make it clear, as in `record output span` for a private helper. What is exported, or used far from where it is defined, needs more. A vague name is wrong at any length.
- What holds an id has a name that ends in `_id`: a `Module_id.t` is a `module_id`, and `module_` is the module itself. An underscore after a keyword is fine.
- Don't identify things by strings. A definition is a symbol with an id, compared by id. Strings are for text shown to people.
- Match on your own variants exhaustively, without a `_ ->` arm where you can, so a new constructor is a compile error wherever it needs a decision. FIRST and recovery sets over token kinds are the exception.
- Use a `bool` only for something with exactly two states. Prefer a labelled argument or a two-constructor variant to a bare `true` at a call site.
- Prefer pattern matching to `fst`/`snd`. Name results with records, not tuples of three or more.
- Prefer typed errors to string errors when code will inspect them.
- Represent "absent" with an option or a variant, never a sentinel.
- Write a string of several lines as `{|...|}`, also as a format string, and not with `\n` and `\` in it. A `\n` at the end of a string of one line is fine.
- Put code needed by more than one library in a shared library; don't copy it.
- Don't search a list for each item of something that can grow: use a `Set` or a `Map`. `List.mem`, `List.assoc` and the like do not compile (`lib/stdx/list.mli`). Match on a few fixed values instead. `List.exists` and `List.for_all` are one pass, as `List.filter` is: fine once, but never for each item of something that grows.
- Hold data that is built once and then indexed or counted in an `iarray`, not a list: its length and indexing are O(1). Use a list for what is built up piece by piece or taken apart with `x :: rest`. `List.length`, `List.nth` and `List.nth_opt` do not compile. Compare the length of a list with `List.compare_length_with` or `List.compare_lengths`.
- **No dead code.** Everything in the repository is used by the compiler or its tools now: no module, function, constructor, field, parameter or dependency that nothing uses, none kept for later, and no code that is commented out. A change that removes the last use of something removes the thing too. The compiler does not warn about an unused `val` in an `.mli`, so search for its uses.
- Format Clam for people to read, everywhere: in tests, `examples/`, documents, comments and pull requests. Each declaration, member of a module type and statement has a line of its own. On one line are only a function with one short statement, a module type with one declaration, and a struct whose members all fit there: `type Point = struct { int x; int y; };`.
- When you write Clam, in `examples/`, documents and pull requests, declare a local with `auto` wherever its initializer already has the type that you want: `auto entry = find(word);`. Write the type otherwise, as in `size_t i = 0;` and `Point p = { 1, 2 };`. A test can use either.

## Documentation

The reader knows C and a little OCaml, and has never seen this compiler. They should be able to open any file and understand what it is for and how it works, without asking and without reading the callers.

- **Show, then explain.** The best documentation here is a small Clam program followed through the code: what goes in, what each step makes of it, and what comes out. Draw what has a shape, such as paths that join, a tree, a layout or a graph, in ASCII. Take the space that this needs.
- **No walls of text.** A paragraph has at most about four short sentences, and a bullet has one fact. Put things to compare in a table. Give the purpose first, then the example, then the edge cases, then why it is so.
- **Put the depth where the difficulty is.** A helper of ten lines needs two sentences. An algorithm that took you an hour to understand needs a walkthrough. Don't pad, and don't say in words what the type says.
- **Every example is true.** It is complete, it compiles or gives the error that the text says, and what is quoted is what you saw. If something is left out or shortened, say so. `clamc` shows most of what you need: `-fsyntax-only` for errors, `--emit-core` for Core, and no flag for the C. The expect tests print the tokens and the trees.
- **Read the implementation before you write about it**, never only the name or the old text. When you change what the code does, change its documentation in the same commit. If the two disagree, find out which is wrong.
- If a function is hard to describe, its name or its design is often the problem. Fix that first.
- **A type says what a value is, not a comment.** If a doc has to say "the result is its process id" about an `int`, give it a type, or change the function so that nobody needs the value: `Process.run` gives an `outcome`, and no process id leaves the module.

### Doc comments

Models to follow: `lib/check/flow.mli` for a module with state, `lib/core_build/core_build.mli` for one with an idea to explain, `lib/lower/operation.mli` for plain functions, `lib/ast/ast_intf.ml` for views, and `lib/check/errors.mli` for diagnostics.

- A module opens with what it is for and where it sits in the compiler. A walkthrough follows if its functions are used together. Group a long list of functions under `{1 ...}` headings.
- The doc of a function opens with the call and names every positional argument, `[close st m kind] closes the node opened at [m], as a [kind].`, and then uses those names. No `@param`.
- It is made of whole sentences that make sense alone. Not "The same, for a tag" or "Of such elements": repeat what is meant.
- What the function does comes first, then the edge cases: when it is `None`, when it raises, what it reports, and what must hold before the call.
- Say what a constructor or a field stands for with the Clam that makes it: `` | Optional of t  (** `T*?`, a pointer that may be null *) ``.
- Where a label says it, use a label and not prose. Two positional arguments of one type that can be swapped by mistake get labels, as `~from` and `~into`.
- A diagnostic has the line of Clam that gets it and its message.
- Leave the doc out only when the name and the type leave nothing to ask, as for `equal`, `to_string` and `at_eof`.
- In an `.ml`, comment a private function that has a real algorithm or a reason that can't be seen, with the same kind of example. Leave the others alone.
- Markup:
  - OCaml goes in `[...]`. Clam goes in backticks, or in `[...]` if it has a brace in it, which odoc takes for markup.
  - Programs, messages and diagrams go in `{v ... v}`, which is shown as it is written. `{[ ... ]}` is for OCaml only, as `ocamlformat` formats what is in it.
  - Put the doc of a variant type before the type. After it, `ocamlformat` moves it to the last constructor. Read a comment again once it is formatted.
  - OCaml reads the strings and comments inside a comment: a single `"` or a `(*p` breaks the file. Write `( *p )`.

### Documents

- `docs/internals/` records how the compiler works, one document per phase, and `architecture.md` is where to start. Read a phase's document before changing it, and update it in the same commit when you change how it works.
- Such a document says what the phase does, follows one program through it, and then has a section for each behaviour, whose heading states it as a fact: "The members of a struct wait until every name is known". It ends with where to look in the code, in reading order.
- It explains ideas that go across modules. What is about one module belongs in its `.mli`: link to that and don't copy it.
- Give the reasons, the traps and the alternative that was not taken. The code can't say those.

## Correctness

- **Be as strict as you can about correctness by default.** Turn on every check that a tool has, as an error, and turn one off only by its name, with the reason beside it. If a check is in the way, fix what it found.
- If something can be wrong, make it a compile error. If it can't be one, make it a check at run time. Never let it pass in silence.
- The C that is generated compiles with no warnings, in every build and not only in the tests (`C_backend.compiler_flags`). A warning in it is a bug in the compiler. Don't hide it with a cast or a flag.

## Performance

Never write quadratic code: the cost for one item must not grow with the number of items, such as a list searched, joined or counted for each one, or a walk of the whole file for each name in it. The only exception is a number that is strictly bounded and always tiny, such as the parameters of one functor. "It is fast enough on the test" is not a bound. Plan the cost before writing the code, and measure it on a large generated program, as [`docs/performance.md`](docs/performance.md) says. That document has the usual traps and what to do instead.

Otherwise, do not add significant complexity for speed, unless it saves time that someone would notice on a realistic program (`docs/performance.md`, "When not to fix it").

## Structure

- **Avoid special cases.** Don't make one type, function or name behave differently by checking for it. A special case usually hides a missing general rule. If there isn't one, stop and ask; the answer is a language decision.
- **Keep the core logic clear with helper modules.** The code of a phase should read as the decisions that it makes. What it takes to carry them out, such as walking a tree, rebuilding a record or following a chain, goes into a small module of its own with a simple interface, also if only one phase uses it. `Mono` says what each type, struct and function really is, and `Core_map` puts that in its place everywhere in Core. Write a new helper module without asking.
- One level of abstraction per function. A function that dispatches on a variant keeps each arm to a line or two; anything longer calls a helper named after the construct.
- The second time some logic is written, factor it out. Each diagnostic message is built in one named helper, so the same mistake reads the same everywhere.
- Mutable state changes only inside a scoped helper, never by setting and resetting by hand. Scopes are immutable values.
- An internal invariant violation raises. Never fall back to a default silently.
- Don't decide control flow by counting diagnostics; have the step return a variant.

## Tests

- Unit tests are ppx_expect tests next to each library. Golden output is reviewed by eye before promoting.
- Test helpers print every diagnostic from every phase they run, so an empty expect block means there were none.
- End-to-end cases live in `test/cases/<category>/` as `name.clm`, with the expected output in `name.stdout` and `name.stderr`, each only when non-empty. A case that needs several files is a directory, and `main.flags` there has options for the command, one on each line. A case that depends on the platform has a `name.only` (or `main.only`), with a line for each system it runs on, as `macosx`, `linux` or `linux arm64`. Categories so far: `syntax` and `c-testsuite` (run with `clamc -fparse-only`), `resolve` (`clamc -fresolve-only`), `types` (`clamc -fsyntax-only`), `run` (`clam run`), `codegen` (`clamc`, with the Core that a module is lowered to in `name.clmcore` and the C in `name.c`) and `same-as-c`, whose files are also compiled as C and must print the same. Every file under `examples/` is also run as a case that must print nothing. A case that stops before there is any C is then compiled as well, only to see that the compiler does not crash.
- Each new feature gets cases, and so does every diagnostic. One that changes what is generated gets a small case in `codegen`, which shows what it is turned into. The C there leaves out what depends on the checkout.
- **Every commit that fixes a bug changes a test, without exception.** Either the expected output of an existing test changes, or the commit adds a test that fails without the fix. If no test changes, nothing is shown to be fixed.
- For every program a feature should accept there are many it should reject, so most of a feature's cases are programs that must not compile. Every "error that names the replacement" in `SPEC.md` gets a case.
- Phrase a diagnostic the way rustc does, and use rustc's own words where it has the same error: `mismatched types`, with the label ``expected `int`, found `bool` `` on the span. Its [style guide](https://rustc-dev-guide.rust-lang.org/diagnostics.html#diagnostic-output-style-guide) applies.
  - The message says what is wrong and makes sense alone: "cannot assign to a `const` value", not the rule ("what is `const` must not be assigned to") and not the fix.
  - The label is short and says what is wrong at that place. Where it helps, add a related span.
  - A `Help` is something that the reader can change. A `Note` is any other fact.
  - Start each in lower case, end it without a full stop, put code in backticks and use the Oxford comma.

## Process

- Do each change in its own git worktree on its own branch, under `.claude/worktrees/<name>`. Such a worktree sits inside the main checkout, so pass `--root .` to every dune command there.
- Commit as you go, one change per commit. Don't sweep unrelated files into a commit.
- Never push or open a pull request unless the user asks.
- Always watch CI after a push to a pull request (`gh pr checks --watch`), and fix what fails. A pull request is ready for review only when CI has passed on its last commit.
- After a pull request is merged, always clean up: remove its worktree and delete its branch, locally and on the remote. Check first that the worktree has no uncommitted changes and that the branch's tip is the pull request's last commit (`headRefOid` in `gh pr view`). A rebase merge changes the commits, so `git branch -d` and `git cherry` can say that a merged branch is not.
- **The description of a review or a pull request reads like `DESIGN.md`.** It explains the change to someone who knows C and has not seen the code of the compiler. It is not a log of what was edited.
  - Open with a sentence that says what a user of Clam can do now, or what no longer goes wrong. Then comes a complete program, what the compiler said about it before, and what happens now, from real output.
  - Then one section for each behaviour that matters. Its heading states the behaviour as a fact: "An alias sees only the modules above it". Under it are a short example, what the compiler says, and why it is so: the reason, what OCaml or C does, and what would go wrong otherwise.
  - Then "How it works", in plain sentences. Follow the example of the opening from the source to the result, and say why each step is needed. Say what a thing is before using its name: "the compiler notes that `s::Point` is really `shape::Point`", and not "`body_of` maps the `Body_id`". Names of functions and fields belong in the next section.
  - Then "Where to look": the few functions to start from, in the order to read them, with what each one does.
  - A table is for values to compare side by side, such as a type before and after. It does not replace the sentences that explain it, and a table of internal names explains nothing.
  - Leave out what a reader can see in the diff. Say what the change costs and which alternative was not taken, if there is one.
  - Read it again as someone who has only the description. If a sentence needs the code to be understood, rewrite it.
- For a bug, give the exact error or crash, and then show the bug itself: the file, the function and the faulty lines, and what is wrong with them. Then show the fix, often a line or two, and why the rest of the diff is needed. A small fix needs only this.
- `editors/tree-sitter-clam` is kept in sync with the compiler's grammar, always. A change to what the parser accepts also changes `grammar.js`, its tests and the generated `src/parser.c`, on the same branch, and `test/accept.sh` must pass. `editors/tree-sitter-clam-core` extends it for the text of Core: regenerate it after either grammar changes, and keep it in sync with `lib/core_text`.
