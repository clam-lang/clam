# Building a program

`c6 build main.c6` writes `target/main/build.ninja` and runs ninja on it. `c6 run` then runs the program, and exits as it does, or with 128 and the signal's number if a signal stops it: 134 for a failed check. ninja and `cc` must be on the `PATH`. `c6c` is the one beside `c6`, or else the one on the `PATH`.

- `Driver.scan` finds the modules: it parses the root and follows each `#include` of a C6 module, in the `.c6` and in the `.c6i`. It checks nothing. This and writing the file happen on every build, so the file always has the modules that the sources name.
- Each module is two steps: `c6c` writes its C and `cc` compiles that. The last step links the objects. The root is compiled with `--root`, which adds C's `main`, and `c6c --runtime` writes the C that is needed once.
- `c6c` does not touch a C file that is already right, and its step has `restat`, so `cc` is then not run.
- `c6c` reads what a module includes from source, so no module waits for another to be compiled.
- `c6c --depfile` lists every file that was read, C headers too, and a change to one compiles the module again. `cc` lists the headers that the C includes, since a change in the body of a function there does not change the C. The interfaces it includes itself are also inputs in the ninja file, so that a `.c6i` which is new is noticed. If it is older than the object, as after a `mv`, it is not.
- A change to a body compiles only its module if it has a `.c6i`. Without one the `.c6` is the interface, so whatever includes it is checked again.
- ninja goes on after an error (`-k 0`), so every module's errors are reported. An included module is a step of its own, so `--own-errors` has each step report only its own module's.
- ninja's own lines about a step that failed are left out, except with `-v`.
- A lock on the build directory keeps two builds from running in it at once.

A step reads the C headers that its module, and the interfaces it includes, name. Several modules that include the same headers each read them, and so does `cc` for each, as in C.
