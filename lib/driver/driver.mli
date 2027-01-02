(** Takes a file through the phases of the compiler.

    Every phase is a function from values to values. The driver is the part that
    reads files: it finds the ones that a module includes, gives each phase what
    it needs, and collects what they report.

    {1 The way of a module}

    This is `clamc main.clm`. On the right is what a phase reports or can find
    wrong:

    {v
      main.clm
          |
      Lexer, Parser              what is not Clam at all
          |                                             ... [parse] ends here
          |
      Modules  <-------------+-- the interface of each module it includes
          |                  +-- the C headers it includes
          |                      names declared twice, files not found
          |
      Resolve                    names in functions that stand for nothing
          |
      Interface.read             types of what is declared at the top level
          |                                           ... [resolve] ends here
          |
      Check                      wrong types
          |
          +-- an error so far, in any file? --> stop: there is no output
          |
      Lower                      makes Core
          |
      Core_check                 only if asked for: a mistake in the compiler
          |
      Mono                       puts what a module is made from in its place,
          |                      and makes the code of the functors it applies
          |
      Core_check                 once more, only if asked for
          |
      C_headers.check_compatible C headers that cannot be in one C file
          |                                  ... [check] and [lower] end here
          |
      the `main` of a Root       that it is there and has the right type
          |
      C_backend                  makes the C
          |
      C_warnings                 what clang finds suspicious in the C
          |                                           ... [compile] ends here
          v
      the text of main.c, and of main.functors.c if there are functors
    v}

    An error does not stop the phases down to the check: each goes on with what
    it can use, so that one run reports the mistakes of all of them. This file
    has one for the parser, one for `Resolve` and one for `Check`, and all three
    are reported:

    {v
    int f() {
        int x = ;
        return "a" + missing;
    }

    int* g() { return 3; }
    v}

    {v
    error: expected an expression, found `;`
    error: cannot find `missing` in this scope
    error: mismatched types
    v}

    {1 What a module needs of another}

    Only its interface: the `.clmi`, or the `.clm` of a module that has none.
    Say `main.clm` includes `counter`:

    {v
      module counter = #include "counter";
                 |
                 v
      is there a counter.clmi? -- yes --> read it. counter.clm is not opened.
                 |
                 no
                 v
      is there a counter.clm?  -- yes --> read it, but not the bodies of its
                 |                        functions
                 no
                 v
      error: cannot find `counter.clmi` or `counter.clm`
    v}

    The interface goes only as far as `Interface.read`, and what it includes is
    read in the same way. Each module is read once, however many include it. One
    that is met again while it is still being read is an error. This is said
    when `x` and `y` include each other:

    {v
    error: cycle detected when including a module
      = note: x includes y includes x
    v}

    So a mistake in a function of `counter.clm` is not found by compiling
    `main.clm`. It is found when `counter.clm` is compiled, which a build does
    as a step of its own. *)

type source = {
  path : Path.t;  (** as it was reached, for people *)
  text : string;
  diagnostics : Source.Diagnostic.t list;  (** sorted by position *)
}
(** A file that was read, with what is wrong in it. *)

type 'a outcome = {
  sources : source list;
      (** every file of Clam that was read, each after the ones that it includes
      *)
  output : 'a option;  (** [None] when a source has an error *)
}
(** What a run gives: the diagnostics of each file and, if none is an error, the
    result. *)

type options = {
  project_root : Path.t;
      (** The names in the C are made from the path of each module from here.
          All modules of a program need the same one, or one would use another
          name than the other defines. *)
  include_paths : Path.t list;
      (** `-I`: where `#include "<name>"` looks, for a module or a C header *)
  defines : string list;  (** `-D`: macros defined before every C header *)
  header_directories : C_compiler.header_directories;
      (** where `<stdio.h>` is looked for after the [include_paths]. One value
          is for all calls, so that the C compiler is asked only once. *)
  verify : bool;
      (** whether to run {!Core_check} after `Lower` and after `Mono`, and raise
          if the types do not agree *)
  constexpr_steps : int;
      (** `-fconstexpr-steps=N`: how many steps a call of a `constexpr` function
          can take where a constant is needed, which [Core_eval.default_steps]
          is if it is not given *)
  constexpr_depth : int;
      (** `-fconstexpr-depth=N`: how many calls can be nested in such a call,
          which [Core_eval.default_depth] is if it is not given *)
  line_directives : bool;
      (** `-g`: whether the C has `#line`, so that a debugger shows the module
      *)
}

type failure = string
(** What went wrong outside the language, as a message: a file that cannot be
    read, or a C compiler that does not run. It is about no place in a file, so
    it is no diagnostic. *)

(** {1 For an editor} *)

type file = {
  path : Path.t;  (** as it was reached *)
  text : string;
  tree : Ast.file;
  origin : Symbol.Body_id.origin;  (** whether it is a [.clmi] or a [.clm] *)
  names : Modules.t;  (** what it declares, with its interface if it has one *)
  named : Named.t Lazy.t;
      (** what its names stand for, as far as the phases note it: the names that
          it declares outside of functions, the members that it declares, and
          the names in the paths in its types and constants outside of
          functions. In the root, and in the `constexpr` functions of the
          others, also the members that its functions use, the parameters,
          variables, types and enumerators that they declare, and the names in
          the paths in functions and initializers. The phases only keep a list
          of these, and the table is made the first time that it is forced, so a
          compile pays for no more than the list. *)
}
(** A file that was read, with what is known of it after `Modules`. *)

type analysis = {
  root : file;  (** the file that was asked for *)
  files : file list;
      (** the root, and each file read for what it declares: the root's own
          interface and those of the modules it includes *)
  loaded : Modules.Loaded.t;
      (** what each module that was read declares to the others, for the
          functions of `Modules` that ask for it. For a root with a `.clmi` it
          has the names of that one. *)
  diagnostics : Source.Diagnostic.t list;  (** of the root only *)
  types : Interface.t;  (** of the root and of the modules it includes *)
  locals : Ty.slot Symbol.Map.t;
      (** the type of each parameter and variable that the functions of the root
          declare, and of each name that a `case` there binds *)
  constants : Interface.constant Symbol.Map.t;
      (** the value of each enumerator and `constexpr` constant that the
          functions of the root declare *)
  unknown_members : Check.unknown_member list;
      (** each name after a `.` in the functions of the root that no member was
          found for, with the type of what is before the `.`, in no order *)
  structs : Ty.structs;
      (** the members of each struct, union and enum union that the root can
          name, also those in its functions *)
  header_places : C_headers.places Symbol.Map.t;
      (** where the names of the C headers it includes are *)
  headers_read : Path.t list;
      (** the C headers that it includes, and those that they include, each by
          the path that clang found it at *)
}
(** What an editor asks about a file: where a name is declared, and what type it
    has. It is there also when the file has errors, as a file that is being
    written nearly always has some. *)

(** The files that are open in an editor, with their texts. *)
module Open_files : sig
  type t

  val none : t

  val add : (Path.t * string) list -> t -> t
  (** [add files t] is [t] with the path and the text of each of [files], in the
      place of the text that [t] has for it. It follows the symbolic links of
      each path, so make it once for a set of files, and use it for every check
      of them. A path where there is no file is left out. *)
end

val analyse :
  ?header_cache:C_headers.Cache.t ->
  ?interface_store:Interface_artifact.Store.t ->
  options ->
  open_files:Open_files.t ->
  Path.t ->
  (analysis, failure) result
(** [analyse ?header_cache ?interface_store options ~open_files path] takes the
    [.clm] or [.clmi] at [path] through the phases down to the check, and gives
    all that they found.

    A file in [open_files] is read from there, so it need not be saved. That
    goes for [path] and for the modules it includes. C headers are always read
    from the disk.

    With a [header_cache], C headers that an earlier call read in the same order
    are not read again, unless they changed.

    With an [interface_store], a file that is read for an `#include` is not
    parsed again if its text and what it includes are the same as when an
    earlier call read it: its {!Interface_artifact} is taken from the store.
    Each file that is read still is in [files], with its tree, and its
    diagnostics are as if it had been read again. *)

(** {1 Compiling one module}

    Each of these takes the path of a file, and goes as far through the phases
    as the picture at the top says. *)

val parse : options -> Path.t -> (unit outcome, failure) result
(** [parse options path] only parses the [.clm] or [.clmi] at [path]. What it
    includes is not read. *)

val resolve : options -> Path.t -> (unit outcome, failure) result
(** [resolve options path] finds what each name in the [.clm] at [path] stands
    for, against the interfaces of the modules it includes. The types of what is
    declared at the top level are read too, but the functions are not checked.
*)

val check : options -> Path.t -> (unit outcome, failure) result
(** [check options path] reports the errors of the module in the [.clm] at
    [path]. That is all that [compile] reports, except for a `main` that is
    missing or has the wrong type, and for what clang says about the C. It also
    says nothing about a `.clm` that is missing or has errors itself, if that is
    only needed for a type that its `.clmi` hides. [compile] has to write that
    type. *)

type lowered = {
  core : Core.t;
  functors : Core.t option;
      (** what is made for the functors that the module applies, or [None] if it
          applies none *)
  files : Path.t list;  (** every file that was read, C headers too *)
}

val lower : options -> Path.t -> (lowered outcome, failure) result
(** [lower options path] checks the module in the [.clm] at [path] and makes
    Core of it, the small language that the compiler has between Clam and C. It
    is as `Mono` leaves it, which is what [compile] makes C of. *)

(** Whether a module is the one with the `main` that a program starts at. *)
type role = Module | Root

type compiled = {
  c : string;  (** the text of the C file, `main.c` *)
  functors : string option;
      (** the text of `main.functors.c`, which has the code of the functors that
          the module applies. It is [None] if it applies none. *)
  warnings_in_functors : source list;
      (** what clang finds suspicious in the bodies of the functors that are
          from other files. It is not found when those files are compiled, as
          there is no C for a functor there. *)
  files : Path.t list;  (** as in {!lowered} *)
}

val compile : options -> role -> Path.t -> (compiled outcome, failure) result
(** [compile options role path] checks the module in the [.clm] at [path] and
    makes C of it. That of a [Root] ends with C's `main`, which calls the
    module's. A [Root] with no `main`, or one that has the wrong type, is an
    error. *)

val runtime : string
(** The C that every program needs once, whatever its modules. It is a file of
    its own, `runtime.c`. *)

val header : string
(** The text of `clam.h`, which the C of every module and {!runtime} include. *)

(** {1 The modules of a program} *)

type scanned = {
  implementation : Path.t;  (** the [.clm] *)
  interfaces : Path.t list;
      (** the files that compiling it reads for the module's own interface and
          for each module it includes itself *)
  applies_functors : bool;
      (** whether there is a `main.functors.c` ({!compiled}), as `main.clm` has
          a `module a = cell(int_ord);` *)
}
(** A module of a program, with what a build has to know to compile it. For
    `main.clm` above, the interfaces are `counter.clmi` alone, or `counter.clm`
    if there is no such file. *)

val included_files :
  include_paths:Path.t list ->
  exists:(Path.t -> bool) ->
  Path.t ->
  string ->
  Path.t list
(** [included_files ~include_paths ~exists path text] is the file that each
    `#include` of a module in [text], the text of the file at [path], reads: the
    [.clmi] of the module, or its [.clm] if it has none, as {!analyse} finds
    them. [exists] says whether a file is there, on disk or open in an editor. A
    module that is not found is left out, and so are C headers. The text is only
    parsed.

    {v
    // main.clm                             included_files gives
    module shape = #include "shape";        shape.clmi, if it is there
    module c = #include <stdio.h>;          nothing
    v} *)

val modules_of_program :
  include_paths:Path.t list -> Path.t -> (scanned list, failure) result
(** [modules_of_program ~include_paths path] is the modules of the program whose
    root is the [.clm] at [path], the root first and each one once. It follows
    each `#include` of a module, in the [.clm] and in the [.clmi], and looks for
    `#include "<name>"` in [include_paths]. The files are only parsed.

    A module that cannot be found is left out, as compiling the one that
    includes it reports it. But one with a [.clmi] and no [.clm] is a failure:
    other modules can be checked against it, and there is nothing to compile for
    it. *)
