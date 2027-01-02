(** Finds two `extern` declarations of one C symbol that differ, among those
    that a module sees.

    C has one `abs` for the whole program, so every module that declares it has
    to say the same:

    {v
    // a.clm
    extern int abs(int n);

    // b.clm
    extern long abs(long n);

    // main.clm
    module a = #include "a";
    module b = #include "b";

    error: `abs` is declared `extern` with different types
      2 |  module b = #include "b";
        |             ^^^^^^^^^^^^ `b` declares it as `long(long)`
        = note: `a` declares it as `int(int)`
    v}

    A function that is `noreturn` in one declaration and not in the other is an
    error too: "`abort` is declared `extern` with and without `noreturn`".

    Neither `a.clm` nor `b.clm` can have this error, as neither sees the other.
    `main.clm` is where they meet. It has the error also if it uses neither.

    A module sees what it declares, what its `.clmi` declares, and what each
    module that it includes shows of what that one sees in turn. The driver
    keeps a {!seen} for each module that it has read:

    {v
    seen by a       a::abs
    seen by b       b::abs
    seen by main    a::abs, b::abs
    v} *)

type seen = Symbol.Set.t
(** The functions and variables declared `extern` that a module sees. Two that
    are the same in C are two symbols here, one for each module. *)

type sources = {
  interface : seen;  (** what the module's own `.clmi` sees, if it has one *)
  own : (Symbol.t * Source.Span.t) list;
      (** what the file declares itself, and where *)
  included : (Source.Span.t * seen) list;
      (** what each `#include` of the file brings, in their order *)
}
(** Where a file has its `extern` declarations from. *)

val seen : sources -> seen
(** [seen sources] is all that is in [sources]. *)

val check :
  known:Interface.t ->
  known_by_others:Interface.t ->
  sources ->
  Source.Diagnostic.t list
(** [check ~known ~known_by_others sources] is an error for each declaration in
    [sources] that differs from an earlier one of the same C symbol.

    - [known] has the types of all of them, as the file knows them.
    - [known_by_others] has the types as the `.clmi` and the included modules
      know them, where an abstract type of this module is still abstract.

    The error is at the module's own declaration if there is one, and otherwise
    at the `#include` that brings the second one. It is about the file as a
    whole if the `.clmi` brings both.

    An abstract type can turn out to be any type, so a difference in one is no
    mistake as long as this module does not know its definition:

    {v
    // lib.clmi
    type Handle;
    extern void close(Handle* handle);

    // raw.clm
    extern void close(int* handle);

    // main.clm
    module lib = #include "lib";
    module raw = #include "raw";      no error: a Handle can be an int
    v}

    Two declarations that already differ in the `.clmi`, or in an included
    module, are reported there and not again. For that, [known_by_others] says
    what was a difference to them. *)

val check_used :
  known:Interface.t ->
  differ:(Symbol.t -> Symbol.t -> bool) ->
  sources ->
  string list ->
  Source.Diagnostic.t list
(** [check_used ~known ~differ sources names] is an error for each C symbol in
    [names] that two declarations in [sources] give different types, which only
    [differ] can say. {!check} lets those pass that differ in an abstract type.
    `Mono` finds what the type is, if the program uses the declarations:

    {v
    // lib.clmi                                // lib.clm
    type Time;                                 type Time = int;
    Time* start();
    extern long time(Time* now, int zone);

    // main.clm
    extern long time(long* now, int zone);
    module lib = #include "lib";

    int main() {
        long now = 0;
        return lib::time(lib::start(), 0) <= time(&now, 0) ? 0 : 1;
    }

    error: `time` is declared `extern` with different types
      1 |  extern long time(long* now, int zone);
        |              ^^^^ `main` declares it as `long(long*, int)`
        = note: `lib` declares it as `long(lib::Time*, int)`
        = note: they differ also where the abstract types are known
    v}

    The error has the types as [known] has them, so it does not show what `Time`
    is. *)
