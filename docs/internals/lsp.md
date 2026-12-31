# Language server

`clam-lsp` is the program that an editor starts to understand Clam. It shows the errors of the open files, shows the type of a name under the mouse (hover), goes from a name to its declaration or its definition, marks the other names in the file that stand for the same thing (highlight), and finds those in all the files of the workspace (references).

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
                               what is the name there?   -->  Cursor
                            <- its type, its place, or   <--  Hover, Definition,
                               the names in the file          Highlight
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
2. The mouse is over `sum`, on the line with `return`. The editor sends that place, as a line and a character in it, both from 0: line 5, character 19.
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

The server keeps a graph of which open file read which files in its last check (`Dependencies`). A change to a file makes these out of date: the file itself, and each open file whose check read it. The next sweep checks only those. Nothing of the Clam is kept from the check before.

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

The checks run on a domain of their own, so that the editor's messages are read meanwhile. Everything that runs the compiler goes there (`Background.on_worker`), also what a request needs. So only that domain ever runs it, and nothing that the compiler keeps is shared between two domains: the cache of C headers, the index of libclang, and the lazy directories of `cc`.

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

## What the name at a place stands for

`Cursor` answers this from what the check found. Where it looks depends on the kind of name:

| The cursor is on | Example | Found in |
|---|---|---|
| a name that a function declares | `copy` in `auto copy` | `Resolve.definition` |
| a name that is declared outside of a function | `area` | `Declarations` |
| a path in a function or an initializer | `shape::sum` | `Resolve.use_at` |
| a type in a declaration outside of a function | `shape::Point` | `Modules.lookup`, or `Modules.lookup_tag` for a tag of C |
| a module in a path | `shape` in `shape::sum` | `Modules.modules_along` |
| a module type | `Ord` in `module s : Ord = a;` | `Modules.lookup_module_type` |
| what is given a type in one | `Key` in `Ord<Key = int>` | `Modules.find` in what `Ord` declares |
| a member or a case that is used | `x` in `copy.x`, `.x = 1` and `case .number(n):` | the `members` that the check noted |
| a member or a case that is declared | `x` in `struct { int x; }` | `Members.declared_by` |

In `module shape = #include "shape";` every word stands for the module. In `module m = a::b;` and `module m = f(a::b);` each name in a path stands for what it names, and every other word for `m`, but not what is in its module type. A functor is a subject of its own (`Functors`), as it is no module. One that a `.clmi` declares is written there and in the `.clm`, with one id, so its declaration is in the first and its definition in the second. One that a module type declares has an id for each module or parameter with that module type, and `Instances.functor_declared_as` goes back to what is written.

These names are looked up from the innermost body that the cursor is in: that of a functor, of a `module m { ... }`, or the file (`names_at`). So `elem::Key` below stands for the `Key` of `outer::elem`, and not for that of `a.clm`:

```c
// a.clm
type Key = char;
```

```c
// main.clm
module elem = #include "a";

module outer {
    module elem {
        type Key = int;
    }

    type Pair = struct { elem::Key a; };
}
```

The bodies that the cursor is in are found from its token up, through the declarations that hold it. Searching the declarations of the file for the one that holds it cost as much as the file was long, and a highlight asks this for many names.

`Declarations` exists because a `Modules.t` has no positions. It goes through the syntax of a file and finds where the name of each symbol is.

`Instances` knows where each module gets its name, if that is not a file. `outer::elem` is one that is written in braces, so it goes to the name before them.

It also exists for a module that has a module type, as `s` in `module s : Ord = a;` or a parameter of a functor. Its names have symbols of their own, which no declaration has. So `s` goes to where `s` is written, and `s::Key` to the `Key` of `Ord`.

A module type is found by what it declares (`Module_types`), as another name for it has the same. One that is inside an instance, such as `one::Step`, is found in the module type that the instance is made from.

What a functor makes is one too. After `module a = cell(int_ord);`, `a::holds` goes to the `holds` in the body of `cell`. That can be in another file, so the instances of all files that were read are looked at. If `cell` has a module type, the declaration of `a::holds` is the `holds` in there, as for any module with one.

### A member is what the check found from the type

Which `x` the `x` of `copy.x` is depends on the type of `copy`, which only the check knows. So the check notes, for each name of a member or a case that it looks up, the body that has it and its index there (`Typed.named_member`). The language server finds them by the offset of the name.

```c
type Point = struct {
    int x; // the member 0 of the body at offset 13
    struct {
        int depth; // the member 0 of the inner body, not of `Point`
    };
};

int sum(Point p) {
    Point copy = { .x = 1, .depth = 2 }; // `x` and `depth` are noted here
    return p.x + copy.x + p.depth;       // and here
}
```

A member of an anonymous struct is one of that struct, as `depth` above, so its name is found in the inner body. A name in a function that the check stopped in before it reached the name stands for nothing.

## Going to a declaration or a definition

### A member goes to its name in the body

A body is known by its module, its file and the offset of its first token, as `struct` (`Symbol.Body_id`). `Definition` finds that token in the file and the name in the body that starts there (`Members.name_in_body`). Its declaration and its definition are the same place.

A body that a functor makes for an application is the one written in the functor. So `count` of `a::Box` and of `b::Box` below go to one line, and a highlight marks them together, as it does `a::checks` and `b::checks`:

```c
module type Any { type Key; }

module boxes(elem : Any) {
    type Box = struct { elem::Key* key; int count; }; // where both `count` go
}

module ints { type Key = int; }

module a = boxes(ints);
module b = boxes(ints);

int total(a::Box* first, b::Box* second) {
    return first.count + second.count;
}
```

A body of an instance of a module type, as `Pair` of `module p : Pairs = q;` where `Pairs` has the body, belongs to the module that made the instance, and not to the one that wrote it. Nothing here finds the module type that it was written in, so such a member goes nowhere, and two of them are compared by their body and index.

### A declaration is in the interface, a definition in the code

A declaration is looked for in the interfaces first, and a definition in the `.clm` files first.

To check `main.clm`, only the interfaces of other modules are read. So the `.clm` of one is read and checked when a definition in it is asked for (`Document.implementation`). The symbols of a module get the same numbers each time it is read, so `sum` is found there by its id.

The `.clm` does not have everything. `Point` above has its body in `shape.clmi`, so that is where it is defined.

### A module type declares, and the code behind it defines

An interface is the module type of a file, so a module type in a file follows the same rule:

```c
module type Counter {
    int next();
}

module one : Counter {
    int count = 0;

    int next() {
        count += 1;
        return count;
    }
}

int main() { return one::next() - 1; }
```

The declaration of `one::next` is line 2, and its definition is line 8. For `module two : Counter = one;` the definition of `two::next` is line 8 too, and that of `two` is `one`.

`next` of `Counter`, of `one` for its users and in the braces are three symbols. `Instances.made_from` goes one step from a symbol towards the code, and `Definition` repeats that until there is no step left. What a functor with a module type makes goes to the body of the functor in this way. In that body, a parameter has no code, so `elem::compare` is defined in the module type.

A functor in a module type follows the rule too. After `module c : Collections = coll;` the declaration of `c::sorted` is the `sorted` of `Collections`, and its definition is that of `coll` (`Instances.functor_in_code`).

The last step that has a place is the answer. A type that only the module type has is defined there.

### A search that comes through an application knows what a parameter is

```c
module type Any { type Key; }

module type CellOf { int size(); }

module type Maker { module make(elem : Any) : CellOf; }

module keys { type Key = int; }

module tools : Maker {
    module make(e : Any) {
        int size() { return 1; }
    }
}

module apply(m : Maker, elem : Any) {
    module made = m::make(elem);
}

module a = apply(tools, keys);

int main() { return a::made::size() - 1; }
```

With the cursor on `m::make` in `apply`, nobody knows what `m` is, and the answer is the `make` of `Maker`. For `a::made::size` it is `tools`, so the definition is the `size` in the braces of `tools`:

| step | leads to | what is known there |
|---|---|---|
| `a` is made by `apply` | `made::size` in the body of `apply` | `m` is `tools`, `elem` is `keys` |
| `made` is made by `m::make` | the `size` that `m::make` makes | the same |
| `m` is `tools` | the `size` in the body of `tools::make` | `e` is `elem`, which is `keys` |

So a step into a functor has bindings (`Instances.step`), and `Definition` keeps them with the search. Each binding also has the search as it was where the argument is written (`given.at`): the argument can be a parameter too, or a module of another file, and only there is it known what that is.

A step from a parameter to its argument also goes back to the names that the search had followed there. The body of one functor can be entered twice with other arguments, and that is no circle.

If the body of `apply` has `module copy = elem;`, then `a::copy` is a module of its own, but it has the names of `keys`. So the module leads to the `copy` in the body, and `a::copy::Key` is just the `Key` of `keys` (`Second_name_of_argument`). A step from that `Key` into the body would be wrong for every other use of `keys::Key`, which is the same symbol.

### What a module of an interface has is defined where the `.clm` says

A `.clmi` can give a module only its module type:

```c
// lib.clmi
module counter : { int add(int n); };
```

```c
// lib.clm
module counter {
    int count = 0;

    int add(int n) {
        count += n;
        return count;
    }
}
```

For a user of `lib`, `lib::counter::add` is a name of the `.clmi`, and the function has another symbol. So `defined_beside_interface` checks `lib.clm` and asks it what it defines `counter` as. The search goes on from there, also if that is a module of another file. It does the same for what a functor of a `.clmi` makes, and for a functor in the module type of `counter`. It remembers where it has been, as two files with a mistake can define a module as each other.

### Each step of a search is a lookup

A step asks what an instance, a `.clm` or a file has for one symbol, module or functor. Going through all the instances or all the declarations for each step would cost as much as the program for each search, and a highlight makes one search for each name it compares. So a request makes a `Definition.context`. For each check that a search goes through, it finds once what the files declare and what each instance leads to, in maps (`Instances.index`, `Module_types.index`). It also checks each `.clm` only once.

Each map keeps the first entry of each key, in the order in which the search went through the list before. So what a search finds does not change.

What is given for a parameter is the exception. It is paired with the parameter at each step that needs it, which costs as much as the module type of the parameter.

### A C name goes to its header

The check gives the places of what the C headers declare (`header_places`). A module of C headers goes to each header that it names (`Modules.header_files`).

Such a place is an offset, so `Definition` reads the header to find the line. It gives only the start of the name and not its end, as a macro can declare a name that is not written there.

### An open file keeps the editor's name

A place is sent with the URI of its file. If the file is open, this is the URI that the editor has for it. Otherwise it is made from the canonical path, with links followed (`Document.uri_of`).

## Marking the names that stand for the same thing

### Two names are the same where they are defined

A highlight marks each name in the file that is spelled like the one at the cursor, and that has the same definition. In this file, from `checks` in `a::checks`, these are the `checks` of the body of `cell`, of `a::checks` and of `b::checks`. From `compare` in `s::compare`, they are that one, the one of `int_ord::compare`, and the one that `int_ord` defines:

```c
module type Ord {
    type Key;
    int compare(Key a, Key b); // where `elem::compare` and `item::compare` are defined
}

module int_ord {
    type Key = int;

    int compare(int a, int b) { return a - b; }
}

module cell(elem : Ord) {
    int checks = 0; // where `a::checks` and `b::checks` are defined

    int same(elem::Key a, elem::Key b) {
        checks++;
        return elem::compare(a, b);
    }
}

module tree(item : Ord) {
    int trees(item::Key a, item::Key b) { return item::compare(a, b); }
}

module a = cell(int_ord);
module b = cell(int_ord);
module s : Ord<Key = int> = int_ord; // `s::compare` is defined by `int_ord`

int total(int x) { return a::checks + b::checks + s::compare(x, x) + int_ord::compare(x, x); }
```

`a::checks` and `b::checks` are two variables when the program runs, but they come from one line of code. Renaming that line renames both, so they are one name here. rust-analyzer does the same for the instances of a generic function.

`Identity` turns what a name stands for into its definition, as `Definition` finds it.

### What only a module type defines is compared by what it is

`elem::compare` and `item::compare` both have their definition in `Ord`. But each stands for what its functor is given, and the two functors are not related. So a definition in the braces of a module type does not count (`Module_type_bodies`). There, two names are the same only if they stand for one symbol, module, functor or module type (`Cursor.same_subject`). The same holds for a name that the search finds no place for.

### Only names spelled alike are looked at

Finding the definition of every name in the file would be wasted on names that cannot be the same. So only those spelled like the one at the cursor are looked at (`Cursor.named`). Each search is a few lookups (see "Each step of a search is a lookup"), so the cost grows with the number of such names.

| file | names spelled alike | time |
|---|---|---|
| 22,500 lines, a local `i` in each of 2,500 functions | 12,500 | 0.11–0.17 s |
| 90,000 lines, the same with 10,000 functions | 50,000 | 0.32 s |
| 2,000 modules that one functor makes, and `checks` of each | 2,001 | 0.03 s |
| 60,000 lines, a member `x` of a struct in each of 10,000 functions, with `p.x`, `q.x`, `s.x` and `.x = 1` there | 50,000 | 0.82 s |

So the `again` of `module again = a;` is not marked from `a`, though it is another name for the same module. A word that is no name, as `#include` in `module shape = #include "shape";`, marks nothing.

A name whose definition is in a `.clm` that the check did not read has that file read and checked, once for each request, as for going to a definition.

### Which names are written is not said

The protocol can mark a name as read or as written. Every name is marked as text, as nothing here knows which.

## Finding references

### References are a highlight in every file that could have one

From `sum` in `main.clm` of the session above, the references are `shape::sum` there, the `int sum(Point* p);` of `shape.clmi`, and the `sum` that `shape.clm` defines. Each name is compared as for a highlight: it has the same definition, or is the same subject where that is in a module type.

The files are the open ones, with the text of the editor, and each `.clm` and `.clmi` in the folders of the workspace, with the text on disk. The editor gives the folders when it starts (`workspaceFolders`, or else `rootUri`).

### Only the files that have the word are checked

A file can only use `sum` if its text has `sum` in it, so the others are not checked. This is how rust-analyzer finds them too. Each file that has the word is checked once, and its names spelled `sum` are compared, so the cost is that of checking those files.

### `_build` and hidden directories are left out

`dune` copies each source into `_build`, so every name would be found twice. A directory whose name starts with `.` or `_` is left out, with all that is in it.

### Without the declaration, the places that declare and define are left out

The editor can ask for the references without the declaration (`includeDeclaration`). Then a name that `Definition` gives as the declaration or the definition of what it stands for is left out: both `sum` of `shape.clmi` and `shape.clm` above.

## Counting characters

The compiler counts bytes. An editor counts bytes if it offers UTF-8, and otherwise UTF-16 code units, so the two differ after a character that is not ASCII. `Text_pos` converts between them.

## What is missing

- Noticing a change on disk to a C header with an extension other than `.h`.
- Going to a member of a body in a module type, as `first` of `p::Pair` after `module p : Pairs = q;`.
- The name of a functor in its declaration, and the name of a parameter in it, stand for nothing: `cell` and `elem` in `module cell(elem : Ord) { ... }`.
- Hover for a type or an enumerator that is declared in a function.
- The place of a C name that is not implemented.
- Options such as `-I` and `-D`.
- References from another file to a module that only a module type defines. Such names are compared by what they are, and `Modules.same_module` compares some modules by the value itself, which two checks make twice. No test covers this yet.

## Where to look

1. `lib/lsp/server.mli` has a session as messages. In `server.ml`, `on_notification` and `changed_on_disk` decide which files are out of date, `check` is a sweep, and `answer` makes a request wait for the check of its file. `check_order.mli` has the order of a sweep.
2. `lib/lsp/background.mli`: the sweeps, and the domain they run on.
3. `lib/lsp/document.mli`: an open file with what its check found and read, and `lib/lsp/dependencies.mli`, the graph of what each read.
4. `lib/lsp/cursor.mli` takes `shape::sum` from a line and a column to its symbol. `members.mli` goes between the name of a member and its body.
5. `lib/lsp/definition.mli`, `lib/lsp/hover.mli` and `lib/lsp/highlight.mli` make the answers. `named` in `cursor.mli` finds the names that a highlight compares, and `identity.mli` compares them. `references.mli` does that in each file that could have one.
6. `analyse` in `lib/driver/driver.mli` does the check.
