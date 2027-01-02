(** Says how to build a program, as a file for ninja.

    Ninja runs commands. It is given a file with the steps of a build, each with
    the files that it reads and the one that it makes, and runs the steps whose
    inputs have changed. This library writes that file. `clam` writes it again
    for every build and then starts ninja.

    {1 A walkthrough}

    A program of two modules has three files: `main.clm`, which includes
    `counter`, and `counter.clm` with its interface `counter.clmi`.

    {v
    // main.clm
    module counter = #include "counter";

    int main() {
        return counter::next(-1);
    }

    // counter.clmi
    int next(int n);

    // counter.clm
    int next(int n) {
        return n + 1;
    }
    v}

    Each module is compiled twice: `clamc` makes C of it, and `clang` makes an
    object of the C. The objects are then linked:

    {v
    main.clm ------+
                   +--> clamc --> main.c ------> clang --> main.o ------+
    counter.clmi --+                                                    |
                   +--> clamc --> counter.c ---> clang --> counter.o ---+--> link
    counter.clm ---+                                                    |      |
                                                                        |      v
                        clamc --> runtime.c ---> clang --> runtime.o ---+    main
                        --runtime

                        clamc --> clam.h         each clang waits for this
                        --runtime-header
    v}

    `main.c` needs `counter.clmi` and not `counter.c`, so no module waits for
    another, and ninja can compile all of them at once. The files are in
    `target/main`, and have longer names than here: `main-3c4f3b90.c`, with a
    part made from the path of the `.clm`, as two modules can have one name.

    If `main.clm` had a `module a = cell(int_ord);`, its `clamc` would make
    `main.functors.c` too, with the code of the functor, and there would be one
    more `clang`.

    {1 What is built again}

    This is what runs for some changes to the program:

    {v
    change                              clamc          clang      link
    ----------------------------------  -------------  ---------  ----
    nothing
    the body of next                    counter        counter    yes
    a new function in both files        counter, main  counter    yes
      of counter
    v}

    In the last row `main` is checked again, as its interface has changed, but
    its C comes out the same. `clamc` then leaves the file as it is, and ninja
    sees that there is nothing to do for `clang` ([restat] in the file).

    What else a module reads, such as C headers and the interfaces that its
    interfaces include, is not known before it is compiled. So `clamc` and
    `clang` write the files that they read to a "depfile", which ninja keeps for
    the next build.

    {1 Only checking}

    `clam check` writes the same file and asks for the target `modules.checked`
    ({!check_target}), which needs the C of every module and nothing else. So
    `clang` never runs, and a build after it has only the C left to compile. *)

type options = {
  include_paths : Path.t list;  (** `-I`: where C headers are looked for *)
  defines : string list;  (** `-D`: macros defined before every C header *)
  verify : bool;  (** whether `clamc` gets `-fverify-intermediate-code` *)
  constexpr_steps : int option;
      (** the [N] of `-fconstexpr-steps=N` that `clamc` gets, if it was given *)
  constexpr_depth : int option;
      (** the [N] of `-fconstexpr-depth=N` that `clamc` gets, if it was given *)
  library_paths : Path.t list;  (** `-L`: where libraries are looked for *)
  libraries : string list;  (** `-l`: what to link with, such as `m` *)
  c_compiler : C_compiler.t;
      (** compiles the C and links it, and tells `clamc` where C headers are *)
  c_flags : string list;
      (** what `CFLAGS` has, given to `clang` after the flags of `clam`, when it
          compiles and when it links, as `make` does *)
}
(** What the user gave to `clam` that a step is given too. *)

type t = {
  compiler : Path.t;
      (** the path of `clamc`. It is an input of each step that runs it, so a
          new compiler compiles everything again. *)
  build_dir : Path.t;  (** where every file that is made goes *)
  project_root : Path.t;
      (** what the names in the C are made from, as in {!Driver.options}. It is
          on the command line of each step, so another one compiles everything
          again. *)
  options : options;
  root : Driver.scanned;  (** the module with `main` *)
  others : Driver.scanned list;  (** all other modules of the program *)
  output : Path.t;  (** the executable *)
}
(** All that is needed to build one program. *)

val c_flags_of_environment : unit -> string list
(** [c_flags_of_environment ()] is the words of the environment's `CFLAGS`,
    split at blanks as `make` splits them, for {!options}. It is empty if
    `CFLAGS` is not set. *)

val check_target : t -> Path.t
(** [check_target t] is the name to give ninja as a target, to compile every
    module to C and go no further. With no target ninja makes the executable.
    There is never a file with this name. *)

val warnings : t -> Path.t list
(** [warnings t] is the file with the warnings of each module, the root's first.
    Each is written when its module is compiled, and kept, so that a build can
    show the warnings of a module that did not have to be compiled again. A
    module with an error has no such file. *)

val errors : t -> Path.t list
(** [errors t] is the file with the errors of each module, the root's first. A
    step only writes it if it fails. One from an earlier build stays there until
    it is removed. *)

val ninja : t -> string
(** [ninja t] is the text of the file for ninja. The paths in it are from the
    directory that ninja is run in. *)
