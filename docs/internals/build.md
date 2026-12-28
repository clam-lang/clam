# Building a program

`clam build main.clm` writes `target/main/build.ninja` and runs ninja on it. `clam run` then runs the program, and exits as it does, or with 128 and the signal's number if a signal stops it: 134 for a failed check. What follows `--` is given to the program, and is taken off the command line before cmdliner reads the rest, as cmdliner would take it for FILE. ninja and `cc` must be on the `PATH`. `clamc` is the one beside `clam`, or else the one on the `PATH`.

- `Driver.scan` finds the modules: it parses the root and follows each `#include` of a Clam module, in the `.clm` and in the `.clmi`. It checks nothing. This and writing the file happen on every build, so the file always has the modules that the sources name.
- Each module is two steps: `clamc` writes its C and `cc` compiles that. The last step links the objects. The root is compiled with `--root`, which adds C's `main`, and `clamc --runtime` writes the C that is needed once.
- `clamc --runtime-header` writes `clam.h`, which all of the C includes, in the build directory beside it. It and `runtime.c` are files in `lib/c_backend`, which dune puts in `clamc` as strings (`Prelude`), so the two always agree and there is nothing to install. Each `cc` waits for it (`|| clam.h`). After the first build it is in the depfiles, and is written only if the text is new, so another `clamc` with the same text compiles nothing again.
- `cc` is run for a debug build: `-g` for a debugger, `-gno-column-info` as `#line` gives it only the lines of the module, and `-O0`, as some compilers optimize if nothing is said (that of nix does).
- `clamc` does not touch a C file that is already right, and its step has `restat`, so `cc` is then not run.
- `clamc` reads what a module includes from source, so no module waits for another to be compiled.
- `clamc --depfile` lists every file that was read, C headers too, and a change to one compiles the module again. `cc` lists the headers that the C includes, since a change in the body of a function there does not change the C. The interfaces it includes itself are also inputs in the ninja file, so that a `.clmi` which is new is noticed. If it is older than the object, as after a `mv`, it is not.
- A change to a body compiles only its module if it has a `.clmi`. Without one the `.clm` is the interface, so whatever includes it is checked again.
- `clam check` writes the same ninja file and asks for the target `modules.checked`, which stands for the C of every module. So it runs `clamc` on what changed and never `cc`, and a build after it only has the C left to compile. It finds what `clamc -fsyntax-only` does and also what clang says about the C (`C_warnings`), and a `main` that is missing or has the wrong type.
- ninja goes on after an error (`-k 0`), so every module's errors are reported. An included module is a step of its own, so `--own-errors` has each step report only its own module's.
- Warnings are printed by every build, also those of a module that is not compiled again. `clamc --warnings` writes a module's to a file beside its C, which is an output of the step, and `clam` prints the files of all the modules when ninja is done. A module with an error has no such file: its step prints its warnings with the errors.
- ninja's own lines about a step that failed are left out, except with `-v`.
- A lock on the build directory keeps two builds from running in it at once.

A path here is a `Path.t` (`lib/fs`) from the command line on, and never a string: it is made with `Path.of_string` where it comes in, and `Fs` reaches the filesystem. The compiler does the same, down to the headers that clang names. A path is a string only for what takes one: a command, clang, or a message.

## Packages

Without a file, `clam check`, `clam build` and `clam run` take a package, or those of a workspace.

- `Project.find` looks for a `clam.toml` in the working directory and then in each one above it. If it is a package's, it looks further up for the first workspace, and takes that if the package is one of its `members`. The `Project.t` has the root, which is the directory of the workspace or of a package on its own, the packages in it and the one that the command was given in. `Project.select` chooses from them, with the name that `-p` gives.
- All the members' manifests are read, also to build one of them, as two with one name would share a directory in `target`. A member without a manifest has the name of its directory, and must have a `src/main.clm`, so that a misspelt member is an error. The working directory is in the innermost member that contains it.
- `Manifest` (`lib/manifest`) reads a `clam.toml` into records that have the shape of the file. `Decode` makes the reader of a table from its keys, over what `otoml` parses, so a new key is a field and a line there, and any key without one is an error. otoml keeps no positions, so only an error in the syntax has a line.
- The build runs in the root, whichever one the command was given in, so the paths in the ninja file and in errors are always the same. The paths in the command's options are made absolute first, as they are from where it was given. The program then runs in that directory too.
- The build's files are in `target/NAME`, as for a file of that name. Several packages are built one after another, each with its own ninja file, and an error in one does not stop the next.

`clam new` and `clam init` are `Scaffold`. Both write what is missing of `src/main.clm`, a git repository, `target/` in `.gitignore` and `clam.toml`. There is no new repository inside another one, or without git. `clam.toml` is written last, so that `clam init` can be run again after a failure. `new` only differs in that the directory must not exist.

## C headers

A step reads the C headers that its module, and the interfaces it includes, name. Several modules that include the same headers each read them, and so does `cc` for each, as in C.