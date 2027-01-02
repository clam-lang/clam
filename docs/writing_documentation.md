# Writing documentation

The reader knows C and a little OCaml, and has never seen this compiler. They should be able to open any file and understand what it is for and how it works, without asking and without reading the callers.

- **Show, then explain.** The best documentation here is a small Clam program followed through the code: what goes in, what each step makes of it, and what comes out. Draw what has a shape, such as paths that join, a tree, a layout or a graph, in ASCII. Take the space that this needs.
- **No walls of text.** A paragraph has at most about four short sentences, and a bullet has one fact. Put things to compare in a table. Give the purpose first, then the example, then the edge cases, then why it is so.
- **Put the depth where the difficulty is.** A helper of ten lines needs two sentences. An algorithm that took you an hour to understand needs a walkthrough. Don't pad, and don't say in words what the type says.
- **Every example is true.** It is complete, it compiles or gives the error that the text says, and what is quoted is what you saw. If something is left out or shortened, say so. `clamc` shows most of what you need: `-fsyntax-only` for errors, `--emit-core` for Core, and no flag for the C. The expect tests print the tokens and the trees.
- **Read the implementation before you write about it**, never only the name or the old text. When you change what the code does, change its documentation in the same commit. If the two disagree, find out which is wrong.
- If a function is hard to describe, its name or its design is often the problem. Fix that first.
- **A type says what a value is, not a comment.** If a doc has to say "the result is its process id" about an `int`, give it a type, or change the function so that nobody needs the value: `Process.run` gives an `outcome`, and no process id leaves the module.

## Doc comments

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

## Documents

- `docs/internals/` records how the compiler works, one document per phase, and `architecture.md` is where to start. Read a phase's document before changing it, and update it in the same commit when you change how it works.
- Such a document says what the phase does, follows one program through it, and then has a section for each behaviour, whose heading states it as a fact: "The members of a struct wait until every name is known". It ends with where to look in the code, in reading order.
- It explains ideas that go across modules. What is about one module belongs in its `.mli`: link to that and don't copy it.
- Give the reasons, the traps and the alternative that was not taken. The code can't say those.
