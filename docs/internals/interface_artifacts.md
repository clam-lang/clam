# Interface artifacts

A check of `main.clm` reads each interface that it includes, and each that those include. The language server checks `main.clm` again at each change to it, and the interfaces have not changed. So the driver keeps what it made of each one, an artifact, in a store, and the next check takes it from there instead of parsing the file and reading its types again. An artifact is to a `.clmi` what a `.cmi` is to an `.mli` in OCaml.

For now the store is in memory only. `clamc` and `clam build` have none, and read every interface from its text, as before.

## One check after an edit

```c
// point.clmi
type Point = struct { int x; int y; };
```

```c
// shape.clmi
module point = #include "point";

type Box = struct { point::Point low; point::Point high; };
```

```c
// main.clm
module shape = #include "shape";

int width(shape::Box b) {
    return b.high.x - b.low.x; // edited to `b.high.y - b.low.y`
}
```

The first check reads `point.clmi`, then `shape.clmi`, and puts an artifact of each in the store. The artifact of `shape` notes that its `#include "point"` found the module `point`, and the fingerprint of the artifact of `point` at that time.

The check after the edit reads the text of each file again, as the text is a part of what an artifact is made from. It parses neither:

```
main.clm            parsed and checked, as it always is
  #include "shape"
    shape.clmi      the text is the one of the artifact
      #include "point"
        point.clmi  the text is the one of the artifact, and it includes nothing
                    --> the artifact of point is used
      found point, with the fingerprint that the artifact of shape notes
    --> the artifact of shape is used
```

"Used" means that the driver goes on as if it had just read the file: it notes its diagnostics, the functors that it applies, its tree, and its types. The types go into the table of all that the check read (`Known_types`), with the modules that the file includes and the imports of C headers that it reaches, as for a file that was parsed. What `Known_types` works out from these, such as the structs of C that the file knows without a body, is worked out again, and not kept. This is the test `an edit of main reads the interfaces from the store` in `lib/interface_artifact/test`.

## An artifact is made from its text, the options and its includes

What the driver makes of a file depends on nothing else. A file finds a type only in what it reaches, so what a sibling read does not count ([check.md](check.md), "A file finds only the types of what it reaches"). So each artifact keeps what it was made from:

| Input | Compared as |
|---|---|
| the text | its hash |
| `--project-root`, `-I`, `-D` | as they are |
| `-fconstexpr-steps`, `-fconstexpr-depth` | as they are: a call of a `constexpr` function in a length can stop at one limit and not at another |
| the module id | as it is |
| whether the file is the `.clmi` or the `.clm` | as it is |
| each `#include`, in the order that the driver followed it | what it finds now: the same module, and the same fingerprint of its artifact, or no module, or C headers that give a module with the same hash |

The fingerprint of an artifact is a hash of all of these, made from each field in turn, so equal inputs give equal fingerprints. It changes when a file that the artifact reaches changes, though its own text does not.

The `.clmi` and the `.clm` of a module have one module id, but a struct of the one is not a struct of the other. So if a module had only a `geo.clm`, and gets a `geo.clmi` with the same text, each file that includes `geo` is read again. This is the test `a module gets a .clmi with the text of its .clm`.

The modules that a file includes are those that its own includes found (`following_includes`). One that the compiler does not follow, as in the body of a functor in a `.clmi`, which is an error, does not count, also if a sibling read that module. Otherwise the artifact would name a module that the next check may not have read. This is the test `an include that is not followed does not count when a sibling reads the module`.

## The names in an artifact do not contain those of other files

The artifact of `shape` has the id of `point` and not its names ([modules.md](modules.md), "An included file is known by its id"). In a chain of files that each include the one before, the names of the last take as much memory as those of the second. Otherwise a store with a file for each artifact would write the names of a file once for everything that reaches it.

To use an artifact, the modules that it names have to be there. They are, as the driver follows its includes first, and each of these adds its module to the table. C headers are in it too, by their files and the file that includes them. This is also what makes the ids safe: the includes find the same fingerprints, so each id leads to the same names as when the artifact was made.

`lib/interface_artifact/test/artifact_size_test.ml` checks this for each way in which a file can name another one. What an artifact keeps for an editor (`names_outside_functions`) still has whole modules in it.

## An error counts only for the files that reach it

A call of a `constexpr` function runs only if the names of the file, and all that it reaches, have no errors, as the function has to be lowered. So an error decides which constants have a value, and what it decides is in the artifact:

```c
// bad.clm
type Bad = struct {
    int[0] none; // error: array length is not greater than zero
};
```

```c
// rows.clm
constexpr int rows(int n) { return n / 2; }
constexpr int ROWS = rows(8);
```

```c
// main.clm
module bad = #include "bad";
module rows = #include "rows"; // its calls run: it does not reach `bad`

int[rows::ROWS] numbers = { 1, 2, 3, 4, 5 }; // error: too many values for `int[4]`
```

If every error of the check so far counted, `ROWS` would have no value here, and the error in `main.clm` would be there only when `rows` is included before `bad`. Worse, the artifact of `rows` would be kept without the value. Once `bad.clm` is right, nothing that `rows` is made from has changed, so it would stay without.

So the driver notes each module that has an error or reaches one that has (`with_errors`), also when it takes the module from the store, and a file looks only at its own includes (`is_error_reached`). An include that leads back to the module that is compiled counts as an error too. It is reported in that module, and not in the file, but what the file has from it is not known. These are the tests `an error of a sibling does not stop the calls of a constexpr function` and `a file calls its constexpr functions again once what it includes is right`.

## An edit of an interface makes the artifacts that reach it again

If `point.clmi` loses its `y`, its artifact is made again, with another fingerprint. `shape.clmi` has the same text, but its include of `point` finds another fingerprint now, so it is made again too. `main.clm` then gets the new `Point`:

```
error: no member `y` on type `Point`
```

This is the test `an edit of an interface is seen by the next check`. An open file is read from the editor's text, so this holds before the file is saved.

## A file is looked for again at each check

An artifact notes that an include found no module. If the module is there at the next check, the include finds it, which is not what the artifact notes, and the file is read again.

## A cycle is never kept

What a cycle gives depends on where the check started. It is reported in the module that is checked when it leads there, and where it closes otherwise (`include_module` in `driver.ml`). So a file in which an include found a cycle, or found the `.clm` of the module that is checked, which has no artifact, is not kept. Nor is anything that includes it.

To see if an artifact can be used, the driver follows its includes. If it cannot, the file is parsed, and its includes would be followed again. A cycle to the root is reported once only (`cycle_of_root`), so the second time would find none. What the look at the artifact followed is given to the reading of the file instead (`following_includes`).

## The headers of C are compared by what they give

What an import of C headers gives depends on the imports that the same check read before it ([c_headers.md](c_headers.md), "A language server reads a header once"). So it is not enough that the file imports the same headers. Each `header_module` has a hash of what it gives, made once when clang reads the headers (`digest`). The artifact notes that hash for each import, and when it is looked at, the imports are read again, which the cache of C headers makes cheap, and the hashes compared.

Reading the imports again also keeps what the driver knows of the C headers as it was: the order in which they are included, how the compiled module wrote them, what conflicts, and the table of all types, where each import is joined to those before it (`Known_types.add_import`).

## The tree is kept beside the artifact

The queries of `lib/semantic` need the tree of each file that a check read, to find the names in it (`Driver.file`). The store keeps the tree beside each artifact. An artifact holds no tree, so that it can be written to a file later.

When artifacts are read from files, no tree will be there. Then the file will be parsed again when a query needs it.

## The `constexpr` functions are kept with the types

A file with no `.clmi` is what others see of its module, and its types can call its own functions. The functor below is checked only when a module applies it, and its constant calls `width` then ([check.md](check.md), "A constant in a type can call a `constexpr` function"):

```c
// cells.clm
constexpr int width(int n) { return 2 * n; }

int[width(1)] pair = {}; // `width` is checked and runs when the types are read

module type Any {
    type Key;
}

module cells(elem : Any) {
    int eight = width(4); // `width` runs again, if something applies `cells`
}
```

So does a file that includes `cells`, as in `int[cells::width(2)] four = {};` ([check.md](check.md), "A call can lead to the functions of other files"). So does the `.clm` of a module whose `.clmi` defines the functions, and every file that includes it. So the artifact has the checked functions, and what each name in them stands for (`Interface_artifact.constexpr`). That is the test `a functor calls the constexpr functions of an artifact`.

They are values. While the types are read, `Constexpr_functions.t` changes as functions are checked and lowered, and `check_all` takes the result out of it. What was lowered stays behind, as the Core of a function has the path of the file in it, which is not an input of the artifact: a path can be written in two ways. A function that is called again is lowered again: once for the functors and the other functions of its file, and once for all the files that include it (`for_others` in `driver.ml`).

An edit of the body of `width` changes the text of `cells.clm`, and so the artifact of each file that reaches it. That is as it should be, as the body can change a length there, and in a file that reaches `cells` only through others. An edit of any other body does the same, though it changes nothing that others see: the text is compared as a whole. In a module with a `.clmi`, only what the `.clmi` defines counts, so an edit of the `.clm` changes the artifact of no other file.

## What it costs

`bench.exe -- --only recheck`, the check of `main.clm` after an edit, when it includes 400 interfaces of 100 declarations each, from one run of `bench/against_base.sh` on a busy machine:

| | time | allocated |
|---|---|---|
| without a store | 779 ms | 168.1 Mwords |
| with a store | 21 ms | 6.4 Mwords |

Each interface is still read from the disk and hashed at each check.

## Where to look

1. `Interface_artifact` in `lib/interface_artifact`: the artifact, its inputs, its fingerprint, and the store.
2. `read_interface` in `lib/driver/driver.ml`: the artifact of the store if it can be used, or a new one.
3. `stored_artifact`, then `make_artifact` and `use_artifact`, beside it.
4. `Document.analyse` in `lib/lsp` and `Semantic.Workspace.check`: the server has one store for as long as it runs.
