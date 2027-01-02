# Describing a review or a pull request

- **The description of a review or a pull request reads like `DESIGN.md`.** It explains the change to someone who knows C and has not seen the code of the compiler. It is not a log of what was edited.
  - Open with a sentence that says what a user of Clam can do now, or what no longer goes wrong. Then comes a complete program, what the compiler said about it before, and what happens now, from real output.
  - Then one section for each behaviour that matters. Its heading states the behaviour as a fact: "An alias sees only the modules above it". Under it are a short example, what the compiler says, and why it is so: the reason, what OCaml or C does, and what would go wrong otherwise.
  - Then "How it works", in plain sentences. Follow the example of the opening from the source to the result, and say why each step is needed. Say what a thing is before using its name: "the compiler notes that `s::Point` is really `shape::Point`", and not "`body_of` maps the `Body_id`". Names of functions and fields belong in the next section.
  - Then "Where to look": the few functions to start from, in the order to read them, with what each one does.
  - A table is for values to compare side by side, such as a type before and after. It does not replace the sentences that explain it, and a table of internal names explains nothing.
  - Leave out what a reader can see in the diff. Say what the change costs and which alternative was not taken, if there is one.
  - Read it again as someone who has only the description. If a sentence needs the code to be understood, rewrite it.
- For a bug, give the exact error or crash, and then show the bug itself: the file, the function and the faulty lines, and what is wrong with them. Then show the fix, often a line or two, and why the rest of the diff is needed. A small fix needs only this.
