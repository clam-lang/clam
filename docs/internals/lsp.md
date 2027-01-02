# Language server

`clam-lsp` is the program that an editor starts to understand Clam. It shows the errors of the open files, shows the type of a name under the mouse (hover), goes from a name to its declaration or its definition, marks the other names in the file that stand for the same thing (highlight), finds those in all the files of the workspace (references), renames a name in all of them, offers the names that can follow a `::` (completion), says what kind of thing each name is so that the editor can colour it (semantic tokens), and formats a file.

It serves one editor over standard input and output, in the Language Server Protocol (LSP). `linol` is the library that reads and writes the messages, over Eio (`Eio_io`). The checks run on a domain of their own, so messages are read while one runs.

```
editor                         clam-lsp: the main domain      the domain of the checks
-----------------------------  -----------------------------  ------------------------
a file is opened or changed -> the files that read it are
                               out of date
                               a sweep checks each one,  -->  Driver.analyse
                               the edited one first
                            <- the diagnostics of each   <--
                               keep what each check found,
                               and the files that it read
hover, or go to, at a place -> wait until that file is
                               up to date
                               ask lib/semantic          -->  Semantic.Summary,
                            <- its type, its place, or   <--  Definition,
                               the names in the file          References
```

## A session

These are three files. Only `main.clm` is open in the editor:

```c
// shape.clmi
type Point = struct { int x; int y; };
int sum(Point* p);
```

```c
// shape.clm
int sum(Point* p) {
    return p.x + p.y;
}
```

```c
// main.clm
module shape = #include "shape";

int area(shape::Point* p) {
    auto copy = *p;
    return shape::sum(p) + copy.x;
}
```

1. The editor opens `main.clm` and sends its text. The server checks it, which also reads `shape.clmi`, and sends back an empty list of diagnostics.
2. The mouse is over `sum`, on the line with `return`. The editor sends that place, as a line and a character in it, both from 0: line 4, character 19.
3. The server turns this into an offset in the text, finds the word there, and then what it stands for: the function `sum` of the module `shape`. It answers with `int sum(Point*)`.
4. The user asks for the declaration of `sum`. The answer is its name in `shape.clmi`.
5. The user asks for the definition. Now the server reads and checks `shape.clm`, which it did not need before, and the answer is the name there.
6. The user changes `copy.x` to `copy.z`. The editor sends the change, and the server checks `main.clm` again. It sends one diagnostic, with the place of the `z`:

   ```
   no member `z` on type `Point`
   unknown member
   ```

7. The cursor is on `copy`. The editor asks which names to mark, and the answer is the two `copy`, on lines 4 and 5.

Asking for an implementation gives the same as asking for the definition.

## Checking

### A change checks again the open files that read it

The server keeps a graph of which open file read which files in its last check (`Dependencies`). A change to a file makes these out of date: the file itself, and each open file whose check read it. The next sweep checks only those. What a check made of each interface that it read is kept, and the next check takes it if neither the interface nor what it includes has changed ([interface_artifacts.md](interface_artifacts.md)). The file that is checked is always parsed and checked again.

```c
// shape.clmi, open
type Point = struct { int x; int y; };

// main.clm, open
module shape = #include "shape";

int f(shape::Point p) {
    return p.x;
}

// notes.clm, open
int count = 0;
```

```
main.clm  ──> main.clm, shape.clmi
notes.clm ──> notes.clm
shape.clmi ─> shape.clmi
```

A change to `notes.clm` checks only `notes.clm`. A change to `shape.clmi` checks `shape.clmi` and `main.clm`. A check reads the interfaces that an interface includes too, so the edges already go to every file that can matter. Nothing has to follow them further.

Some changes can make an include find another file, or a file where there was none. The graph has no edge for a file that an include looked for and did not find. So opening or closing a file in the editor, and creating or deleting one on disk, make every open file out of date. A check that failed makes its file read every file, as what it read is not known.

The file that was edited last is checked first, and its diagnostics are sent before the others are checked.

### Changes that come during a check are checked together

A change only makes the files stale and starts a new revision. A fiber checks them in sweeps (`Background`): a sweep checks each open file that is out of date, one after the other. A sweep that a newer change overtakes stops after the file it is checking, and sends nothing more. The next sweep checks the newest text:

```
messages   open a.clm    change a.clm   change a.clm     hover a.clm
revision   1             2              3                (waits)
sweeps     [check 1 ..........]x  [check 3 ...........]  answered
```

Twenty changes 20 ms apart, in a file of 22,000 lines that takes about 200 ms to check, give one sweep of the last text. The hover after them is answered about 200 ms after the last change. When each change was checked before the next message was read, it took 3.4 to 3.8 s.

The checks run on a domain of their own, so that the editor's messages are read meanwhile. Everything that runs the compiler goes there (`Background.on_worker`), also what a request needs. So only that domain ever runs it, and nothing that the compiler keeps is shared between two domains: the cache of C headers, the store of interfaces, the index of libclang, and the lazy directories of `clang`.

### A request waits only for its own file

A request about a file waits until that file is up to date: no change since its last check is to a file that it read (`answer` in `server.ml`). Changes to other files don't hold it up. A file that a request waits for is checked first in each sweep (`Check_order`), so the wait is at most the file being checked plus this one.

In a file of 22,000 lines, typed in every 50 ms, each sweep is overtaken while it checks that file. A hover on a small file, asked during the typing, was answered only after the typing stopped: about 2.8 s later in that test. Now it's answered in about 0.3 s.

The diagnostics of a file are sent before the requests that wait for it are answered. A request about a file that is not open is answered at once, by `linol`.

If the file of a request changes while it waits, the text that it was about is gone. The editor gets the error `ContentModified` and asks again, as rust-analyzer does.

What a change means for the checks is decided as its message is read (`on_notification`). `linol` calls the handlers of changes in fibers, which can run after the next message.

### When the input ends, the last changes are still checked

Without an `exit`, the server sends the diagnostics of the changes that came last before it stops. The tests write all their messages at once and then read every reply. After `exit` it stops at once.

### A C header is read once, until it changes

The server keeps one `C_headers.Cache` for as long as it runs, and gives it to every check. Reading `<stdio.h>` takes clang about 40 ms, and the rest of a small file takes less than one. So the second check of a file that includes it takes about 1 ms, and so does a check of another file that includes the same headers first. A header is read again when it changes on disk, or one that it includes does. `docs/internals/c_headers.md` has how this works.

### A change on disk counts too, if the editor says so

The files that read a `.clm`, `.clmi` or `.h` are also checked again when it changes on disk. A module that is open is the exception, as the editor has its text. A C header is read from disk even when it is open, so saving one counts. The server asks the editor to watch for these (`watch_files` in `server.ml`).

- The editor decides which directories it watches. That is usually the workspace.
- An editor that cannot watch files says nothing. Then a change on disk is seen when a file that read it is checked again, as after an edit to that file.

### A file need not be saved

`Driver.analyse` checks one `.clm` or `.clmi`. It reads a file that is open in the editor from there, and any other from disk. It gives what it found even when the file has errors, as a file that is being written nearly always has some.

### Each file gets only its own diagnostics

An error in an included file is not shown in the one that includes it.

Something can also go wrong outside the language, such as a file that cannot be read. That becomes a diagnostic at the start of the file. So does an exception, which is a mistake in the compiler. It is logged, and the other files are still checked.

## Requests are answered by `Semantic`

What a name stands for, where it is declared or defined, and which names are the same thing are questions about the compiler, and `lib/semantic` answers them ([semantic.md](semantic.md)). The server only converts. For a request about `sum` in `main.clm`:

```
the request                    lib/lsp                           lib/semantic
-----------------------------  --------------------------------  ---------------------------------
main.clm, line 4, character 19 Text_pos.offset: the offset 101
                               Document.workspace: the open
                               files, the folders, and the check
                               of main.clm                   ->  Definition.at Definition
                                                                   workspace main.clm 101
                                                             <-  shape.clm, its text, 4..7
a Location                 <-  Document.uri_of, Text_pos.range
```

Each request has its own `Semantic.Workspace`. It has the files that are open when the request is answered, and the last check of the file of the request, which is not made again. That check is up to date with every file that it read, and other open files may have changed since. So a file that a query checks in the workspace, such as the `.clm` beside a `.clmi`, or another file for the references, has the newest text of the editor. Each request has one adapter of a few lines: `Hover`, `Definition`, `Highlight`, `References`, `Rename`, `Completion` and `Semantic_tokens`.

A hover is the summary of the name (`Semantic.Summary`), a line of Clam, in a block of Markdown.

### A file has the name that the editor knows it by

A place is sent with the URI of its file (`Document.uri_of`). The compiler knows a file by its canonical path, with links followed, but an editor takes another path to the same file for another file, outside of its workspace. Say that the folder of the workspace is `/home/me/link`, a symbolic link to `/home/me/real`:

| Canonical path | URI | Why |
| --- | --- | --- |
| `/home/me/real/main.clm`, open | as the editor opened it | it is open |
| `/home/me/real/lib/a.clm` | `file:///home/me/link/lib/a.clm` | it is in the folder |
| `/usr/include/stdlib.h` | `file:///usr/include/stdlib.h` | it is in no folder |

A file can be in several folders. The innermost counts, and of two folders that are the same directory, the one that the editor gave first. A link in a folder that leads out of it is followed, so a file there is in no folder.

### Which names are written is not said

The protocol can mark a name as read or as written. Every name is marked as text, as nothing here knows which.

### The folders of the references are the editor's

The references are looked for in the open files and in the folders of the workspace ([semantic.md](semantic.md)). The editor gives the folders when it starts (`workspaceFolders`, or else `rootUri`), and asks with or without the declaration (`includeDeclaration`).

## A rename is asked in two steps

An editor renames in two requests. `textDocument/prepareRename` comes when the user asks to rename the name under the cursor, and `textDocument/rename` once the user has typed the new name. `Rename` answers the first with `Semantic.Rename.prepare` and the second with `Semantic.Rename.at` ([semantic.md](semantic.md), "A rename follows what is matched by name"). These are two files, both open:

```c
// ord.clmi
module type Ord {
    type Key;
    int compare(Key a, Key b); // the cursor is on `compare`
}
```

```c
// main.clm
module ord = #include "ord";

module ints {
    type Key = int;

    int compare(int a, int b) { return a - b; } // renamed: `ints` is matched against `Ord`
}

module s : ord::Ord<Key = int> = ints;
```

The prepare is answered with the range of `compare`, line 2, characters 8 to 15, from 0. A rename to `order` is answered with a `WorkspaceEdit` of one edit in each file, as the server sent it, with the directory shortened to `/w`:

```
{"changes": {
  "file:///w/main.clm": [{"newText": "order", "range": {"end": {"character": 15, "line": 5}, "start": {"character": 8, "line": 5}}}],
  "file:///w/ord.clmi": [{"newText": "order", "range": {"end": {"character": 15, "line": 2}, "start": {"character": 8, "line": 2}}}]}}
```

### Prepare refuses only what is cheap to know

The prepare reads only the name and the check of its file, which the request already has. So it refuses no name, a file with errors, a name of a C header or the compiler, and the rest that [semantic.md](semantic.md) lists under "`prepare` refuses what the name and its file show". Errors in another file, a declaration outside the workspace, and a new name that is bad or clashes with another come only with the rename. A refusal is the error `RequestFailed` with the message, which the editor shows, as LSP 3.17 says for a request that was valid and could not be done:

```
cannot rename while `main.clm` has errors
```

The protocol lets the prepare give a placeholder besides the range, but `linol` has only the range. The editor then takes the text in it, which is the name.

A client may be told that the server prepares renames only if it says that it can (`prepareSupport`). Another client is told `renameProvider: true`, and sends only the rename.

### The edits are in the text that the editor has

Each range is counted in the text that the rename read the file at. For an open file that is its text in the editor, saved or not, as `Document.workspace` gives the open files to `Semantic`. A file that is not open is read from disk. The edits are in `changes`, by URI, which every client takes. `documentChanges` would add the version of each open file, so that the editor refuses an edit of a file that changed since the rename read it. It was not taken, as the workspace of a request has no versions yet, and a client may not take it (`workspaceEdit.documentChanges`).

## A completion is asked at each `:`, `.` and `>`

An editor asks for a completion (`textDocument/completion`) when the user writes the start of a word, or one of the trigger characters that the server names. Those are single characters, so the server names `:`, `.` and `>`, and `Semantic.Completion` gives nothing unless there is a `::`, a `.` or a `->` before the word, as tokens: not for `a > ` or the `.` of `1.5` ([semantic.md](semantic.md), "A completion asks the compiler with a name that nothing has"). An answer with nothing in it is an empty list and no error.

Here `lib.clm` is open, and the user has just written `lib::`:

```c
// lib.clm
int `type` = 1;
```

```c
// main.clm
module lib = #include "lib";
int f() { return lib::; }
```

The answer, as the server sent it:

```
{
  "isIncomplete": false,
  "items": [
    {
      "kind": 6,
      "label": "type",
      "textEdit": {
        "newText": "`type`",
        "range": {
          "end": { "character": 22, "line": 1 },
          "start": { "character": 22, "line": 1 }
        }
      }
    }
  ]
}
```

- `isIncomplete` is false: all names of the module are there, so the editor filters them as the user goes on, and does not ask again.
- The range of the edit is the word at the cursor, which is empty here. A `label` is what the editor shows and filters by, and `newText` has the backticks that a name needs if it is a keyword.
- The protocol has no kind for a type, a functor or a module type. They get the closest one: `Struct`, `Module` and `Interface`.

As for any request, the answer is about the text that the editor has at that moment, so the request waits for the check of that change. Then the file is checked once more, with a name at the cursor. In a file of 4,000 functions that uses a module with 4,000 names, the second check and the answer take about 95 ms, of which 80 are the check. In a small file that uses the same module it is 0.5 ms.

### The edit of a member has the operator in it if that changes

```c
type Person = struct { int id; int age; };
int first(Person*? p) { return p.ag; }   // the cursor: after `ag`
```

`p` can be null, so `age` has to give `p!.age`, and the edit has to reach before the word. This is the item for `age`:

```
{
  "filterText": ".age",
  "kind": 5,
  "label": "age",
  "sortText": "000001",
  "textEdit": {
    "newText": "!.age",
    "range": {
      "end": { "character": 35, "line": 1 },
      "start": { "character": 32, "line": 1 }
    }
  }
}
```

- The range is `.ag`. An editor compares what is in the range with the `filterText`, or with the `label` if there is none. `.ag` does not fit `age`, so the `filterText` is `.age`.
- What is between the operator and the word is in both texts as it is: `p -> /* years */ ag` becomes `p!. /* years */ age`.
- `sortText` keeps the members in the order of their declaration. An editor sorts by the label without it.

The protocol also has `additionalTextEdits`, which change the text in other places. It says that these are for "text unrelated to the current cursor position", as an import at the top of the file. So they are used only where the main edit can't do it. It has to be on one line, and the operator can be on another one than the word:

```c
    return p-> // years
        ag;
```

Here the main edit replaces `ag`, and an additional one the `->`. If the operator stays as it is, as for a `Person*`, the range is the word alone, as after a `::`.

## The semantic tokens are the names of a file

The syntax does not say whether `LIMIT` in `n * LIMIT` is a variable or a constant, or whether `n` is a parameter. An editor asks for that with `textDocument/semanticTokens/full`, and `Semantic.Name_kinds` has the answer. For this file

```c
constexpr int LIMIT = 3;
int twice(int n) { return n * LIMIT; }
```

the server sends `{"data":[0,14,5,5,3,1,4,5,3,1,0,10,1,4,1,0,12,1,4,0,0,4,5,5,2]}`: five numbers for each name, which [semantic_tokens.mli](../../lib/lsp/semantic_tokens.mli) explains. What they stand for is this:

| Name | Type | Modifiers |
| --- | --- | --- |
| `LIMIT` | `variable` | `declaration`, `readonly` |
| `twice` | `function` | `declaration` |
| `n` | `parameter` | `declaration` |
| `n` | `parameter` | |
| `LIMIT` | `variable` | `readonly` |

- Only names have a token. An editor colours keywords, literals and comments by the syntax, as with `editors/tree-sitter-clam`, and puts the tokens on top.
- Besides `declaration`, a name can have these modifiers:

  | Modifier | What has it |
  | --- | --- |
  | `readonly` | a constant, an enumerator, and a variable, a parameter or a member that is itself `const`: `q` in `int* const q`, and not `p` in `const int* p` |
  | `abstract` | a type whose definition is not known in the file, as after `type Key;` |
  | `defaultLibrary` | what a header declares that the C compiler finds by itself, as `<stdio.h>` |

- The name of an alias, as `b` in `module b = a;` and `shape` in `module shape = #include "shape";`, has no `declaration`, as it declares no module of its own ([named.mli](../../lib/named/named.mli)).
- A parameter of a function without a body, as `p` in `int sum(Point* p);`, has no token, as no phase notes it.
- A name whose kind is not known has none, such as one with an error. It keeps the colour that the syntax gives it.
- A token's place is counted from the one before it. The characters between the two are counted once, so a long line with many names costs no more than many short ones.
- The server answers only for the whole file. The protocol also has a request for the lines on the screen (`range`), and one for what changed since the last answer (`full/delta`). They would save bytes, and for the second the server would have to keep the last answer of each file. Neither saves the check, which the request waits for.

## Formatting is `clam-fmt` with the editor's indentation

A request to format a file formats the text that the editor has, saved or not, with `Formatter` ([formatter.md](formatter.md)). It needs no check, so it does not wait for one. It runs on the domain of the checks, as all that runs the compiler does. If the file changes meanwhile, the editor gets `ContentModified`, as for the other requests.

The options are those of the `.editorconfig` files around the file, as for `clam-fmt`. The editor's `tabSize` and `insertSpaces` fill in what those leave out. The editor sends no width, so it is 80 columns unless `max_line_length` says otherwise. With `tabSize` 8, `insertSpaces` false, and this `.editorconfig`:

```
[*.clm]
max_line_length = 40
```

this file

```c
void f(int n) { for (int i = 0; i < n; i++) { print(c"%d of %d\n", i, n); } }
```

is indented with tabs that count 8 columns, so the call does not fit in 40:

```c
void f(int n) {
	for (int i = 0; i < n; i++) {
		print(
			c"%d of %d\n",
			i,
			n
		);
	}
}
```

The answer is an edit for each run of lines that changed, as rust-analyzer does, so that the editor keeps the cursor, the folds and the marks in the other lines. With the editor's `tabSize` 4, this file

```c
int  x;
int y;
int  z;
```

gets two edits, which replace the first and the third line, and are both places in the text that the editor has:

```
1:1-2:1  "int x;\n"
3:1-4:1  "int z;\n"
```

`Line_diff` finds the lines ([line_diff.mli](../../lib/line_diff/line_diff.mli)). It keeps the lines that both texts start and end with, and compares those between with Myers' algorithm, whose time grows with the number of lines times the number of lines removed and added. If that is over 1000, it stops, and all from the first line that changed to the last one is one edit. So the time stays linear in the size of the file, also when the indentation of the whole file changes: on 50,000 lines it is about 20 ms, however many change. A line that changes only at its end, such as the last one without a newline, is a line that changed.

| the formatter gives | the answer |
| --- | --- |
| a new text | an edit for each run of lines that changed, or one from the first to the last if over 1000 lines are removed and added |
| the same text, or `// clam-fmt: off` | no edits |
| syntax errors | no edits: the diagnostics show them |
| a wrong `// clam-fmt:` comment | an error with its message and its line, as nothing else shows it |
| `Changed_program`, or an `.editorconfig` that cannot be read | an error that says so |

## Counting characters

The compiler counts bytes. An editor counts bytes if it offers UTF-8, and otherwise UTF-16 code units, so the two differ after a character that is not ASCII. `Text_pos` converts between them.

## What is missing

- Noticing a change on disk to a C header with an extension other than `.h`.
- Asking the editor for the semantic tokens again (`workspace/semanticTokens/refresh`) when another file changes. If a function of an interface becomes a variable, its names in an open file keep their colour until the editor asks again, as after an edit there.
- What `lib/semantic` cannot answer yet ([semantic.md](semantic.md), "What is missing").

## Where to look

1. `lib/lsp/server.mli` has a session as messages. In `server.ml`, `on_notification` and `changed_on_disk` decide which files are out of date, `check` is a sweep, and `answer` makes a request wait for the check of its file. `check_order.mli` has the order of a sweep.
2. `lib/lsp/background.mli`: the sweeps, and the domain they run on.
3. `lib/lsp/client_files.mli`: the open files and the folders of the editor, and the URI of a file. `lib/lsp/document.mli`: an open file with what its check found and read, and the workspace of a request about it. `lib/lsp/dependencies.mli` is the graph of what each read.
4. `lib/lsp/hover.mli`, `definition.mli`, `highlight.mli` and `references.mli` convert a request to a query of `lib/semantic` and its answer back. The queries are in [semantic.md](semantic.md).
5. `lib/lsp/rename.mli` answers the two requests of a rename, and `TextDocumentPrepareRename` and `TextDocumentRename` in `on_request_unhandled` of `server.ml` give them the workspace. `lib/semantic/rename.mli` has what a rename changes and refuses.
6. `lib/lsp/completion.mli` answers a completion, from `on_req_completion` in `server.ml`. What is offered is in `lib/semantic/completion.mli`.
7. `lib/lsp/semantic_tokens.mli` writes the kinds of `lib/semantic/name_kinds.mli` as the numbers of the protocol.
8. `lib/lsp/formatting.mli` answers a request to format a file, and `format` in `server.ml` gives it the editor's text. `lib/line_diff/line_diff.mli` finds the lines that changed.
9. `analyse` in `lib/driver/driver.mli` does the check.
10. `lib/lsp/test/server_test.ml` talks to the server as an editor does: the diagnostics, changes in the editor and on disk, the URIs of files, formatting, and one case for each request about a name, with text before the names that UTF-16 counts differently from bytes, and a client that offers UTF-8. What the queries find is tested in `lib/semantic/test` ([semantic.md](semantic.md), "A test writes its answers under the code"). `Client.check` asks the requests about names at the tags of such a fixture through the protocol, and checks the answers and the diagnostics against its marks. A column of a mark is a character, so a mark lines up under text after `é` or `𝑥`, and the client turns it into UTF-16 code units, or bytes for a client that offers UTF-8. A line `//- /link -> /real` in a fixture makes a symbolic link. The cases of diagnostics over several changes, and of formatting, print lines and columns, as an edit or a sequence of changes is no place under a line. `rename_test.ml` asks prepare and rename at the tags of a fixture with `Client.check_rename`, and checks the edits against its marks with `Rename_checks`. `completion_test.ml` asks for completions at the cursors of a fixture with `Client.check_completion`, and checks them with `Completion_checks`. `semantic_tokens_test.ml` prints the tokens of a file as marks under it, with `Client.print_semantic_tokens`.
