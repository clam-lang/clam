# The formatter

`clam-fmt` gives a file of Clam its one layout for the options it is given, and a file can be left out. It uses the lexer and the parser and nothing after them, so a program with a wrong type can be formatted and one with a syntax error cannot.

The options are how long a line can be, in columns or without a limit, and what one level of indentation is: a number of spaces, or a tab that counts as a number of columns. The default is 80 columns and 4 spaces ([`Formatter.Options`](../../lib/formatter/formatter.mli)).

`clam-fmt` takes the options of a file from the `.editorconfig` files around it ([`Editorconfig`](../../lib/editorconfig/editorconfig.mli)), and the default for what they leave out. This repository has no `.editorconfig`, so every file in it has the default. Standard input has no path, so it has the default too. The language server takes the options in the same way, with the editor's indentation in place of the default ([lsp.md](lsp.md)).

| `.editorconfig` | options |
| --- | --- |
| `indent_style = tab`, `tab_width = 8` | `Tabs 8` |
| `indent_size = 2` | `Spaces 2`: the style of the default |
| `max_line_length = 100` | `Columns 100` |
| `max_line_length = off` | `Unbounded` |

```
source  --Lexer, Parser-->  tree and comments  --Layout-->  Doc  --Doc.render-->  text
```

## One line through the formatter

```c
void f() {
    print(name,message_of(error)); // why
}
```

The tree has the tokens and not the comment. [Trivia](../../lib/formatter/trivia.mli) finds that `// why` is the last thing on the line of the `;`, so it belongs to that token.

[Layout](../../lib/formatter/layout.mli) goes down the tree and makes a document. It does not decide where lines end. It says where they can end, and which of these places go together:

```
group( print( nest( softline  name,  line  group( message_of( ... ) ) ) softline ) )  ;  // why
```

[Doc](../../lib/doc/doc.mli) then decides for each group, from the outside in. With the default options, the outer one fits in 80 columns, so every `line` in it is a space and every `softline` is nothing:

```c
    print(name, message_of(error)); // why
```

If it did not fit, each argument would get a line of its own, and the group of `message_of` would be asked again.

## A group is on one line, or all of its lines are broken

This is the algorithm of Wadler's "A prettier printer", in the strict form of Lindig's "Strictly Pretty". There is no way to fill a line with as many items as fit. With that, one longer item moves all those after it, and a change of one word is a diff of ten lines. The cost is that a long table of numbers has one on each line.

Printers that search for the best of all layouts were not taken either. Why they choose what they do is hard to see from the result.

## The lines of the source do not count

The same tokens and comments give the same text, however they were written. There are two exceptions:

- An empty line between two items stays, and several become one. Braces that fit on one line have none.
- A comment belongs to the token before it if it ends the line of that token, and to the token after it if not.

To have an initializer that fits on one line stay on several, end it in a comma:

```c
type P = struct { int x; int y; };

P a = { 1, 2 };
P b = {
    1,
    2,
};
```

The comma is a token, so the rule still holds. Prettier looks at whether there is a newline after the `{` instead, and there the result depends on the layout before.

## A comment never breaks the line that it follows

A comment to the end of a line has no width, so this `if` stays on one line however long the comment is:

```c
int f(int done) {
    if (done) return 1; // there is nothing left to do
    return 0;
}
```

But nothing can come after such a comment on its line. So a group that goes on after one is broken, as the arguments here:

```c
f(
    a, // first
    b
);
```

`Doc` knows this of every `line_comment`, and `Layout` has no case for it.

A comment before an item is written before the group of the item is opened (`with_comments_first`). Otherwise its newline would be in the group, and would break it.

## No token is added, removed or joined

The layout only chooses white space. In `- -x` the space has to stay, as `--x` is something else. Where two tokens go together without a space, and had one in the source, `Layout` runs the lexer on the two to see if they stay the same.

`Formatter.format` compares the tokens and comments of the result with those of the source, and raises `Changed_program` if they are not the same. That is a bug in the formatter, and the file is not written.

## A file is left out by a comment at its top

```c
// clam-fmt: off, as the columns line up
const int[4] identity = {
    1, 0,
    0, 1,
};
```

The comment has to be before the first token, and what is after `off` is for the reader. The file is not parsed, so it can also have syntax errors.

There is no such comment for a part of a file. The formatter would then need to know where the part ends in the tree, and how far to indent what is around it.

A comment that starts with `clam-fmt:` and does nothing, as it is misspelled or further down, is an error. Otherwise the file would be formatted without a word.

## The tests format every program there is

`test/format/every_file.ml` takes each file of the test cases and the examples that has no syntax error. It checks that:

- the tree of the result is the same
- formatting the result again changes nothing
- the result is the same with each token of the source on a line of its own, but for empty lines. This is only for files without comments.
- the first two still hold with comments put between the tokens

It also fails on a file that is not formatted with the options that `clam-fmt` takes for it. A case whose layout is what it tests is turned off with a comment. A file with a syntax error can be laid out in any way.

## Where to look

1. `lib/doc/doc.mli`: what a layout is made of.
2. `lib/formatter/layout.mli`: the rules for each construct.
3. `lib/formatter/layout.ml`: `separator` says what is between two parts of a node, and `node` which nodes have a layout of their own. `brackets` and `with_bodies` are the two large ones.
4. `lib/formatter/trivia.mli`: which token a comment belongs to.
5. `lib/formatter/test/formatter_test.ml`: each rule on a small program.