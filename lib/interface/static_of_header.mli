(** The errors for a program that would have another copy of something of a C
    header than it seems to.

    {v
    // counter.h
    static int counter = 5;
    static int next(void) { static int n; return ++n; }
    v}

    Each C file that includes `counter.h` has its own `counter`, and its own
    `next`. So there is one rule: the code that uses such a name has to be in
    the C file that the name is from, which is that of the file with the
    `#include`. {!other_copy} is that rule.

    In Clam, a name can get into another C file without a header in sight:

    {v
    // lib.clmi
    module h = #include "counter.h";
    module type Counts { int counter; }
    module s : Counts;

    // lib.clm
    module s = h;                in_module: whoever includes `lib` would read a
                                 copy of its own as `lib::s::counter`

    // main.clm
    module lib = #include "lib";
    module own = #include "counter.h";

    module type Counts { int counter; }

    module bump(by : Counts) {
        int up() { return by::counter + own::counter; }
    }                            in_body: the code of a functor is in another C
                                 file than that of `main` (Mono.together)
    module a = bump(own);        in_argument, for the same reason

    int main() {
        return own::counter      right, as `main` includes this one
            + lib::h::counter;   through_another_file: this is of `lib`
    }
    v}

    `lib/c_headers/own_copies.mli` says what counts. A variable that is `const`
    all through has the same value in each copy, though not the same address,
    and is accepted. So is a `static inline` function.

    [Interface] finds the arguments and what a `.clm` defines, and [Check] the
    names in functions and initializers. Both ask [real_value] of
    {!Interface.declarations} first, as `own::counter` is one of a header after
    `module own : Counts = h;`. No later phase has to look: what a `.clmi` keeps
    to itself is checked in its `.clm`. *)

(** Whose code uses a name. *)
type user =
  | Functors  (** the code of functors, which has a C file of its own *)
  | Files_that_include_this_one
      (** what sees a module of the `.clmi`, and not what defines it *)
  | File of Symbol.Module_id.t  (** a file, in no functor *)

type t = {
  path : string list;  (** the modules that it is in, [[ "inner" ]] *)
  name : string;  (** what the module type or the program calls it *)
  static : C_include.static;
      (** what each C file has its own of. It has another name than [name] for a
          pointer to it, or for a macro such as `#define NEXT (counter + 1)`. *)
  included_by : Symbol.Module_id.t;  (** the file with the `#include` *)
}
(** A function or a variable `inner::counter` that stands for one of a header.
*)

val other_copy :
  user ->
  path:string list ->
  name:string ->
  Symbol.t ->
  C_include.static ->
  t option
(** [other_copy user ~path ~name symbol static] is the name [path::name], if
    [user] is in another C file than the one that it is from. The name stands
    for [symbol], one of a C header that uses [static]. It is [None] for a
    [File] that includes the header itself.

    It raises if [symbol] does not say which file includes it
    ({!Symbol.include_by}). *)

val in_module : t -> Source.Span.t -> Source.Diagnostic.t
(** [in_module static span] is the error for a module that the `.clmi` declares,
    where the `.clm` defines it at [span] as one that has [static]: at `h` in
    `module s = h;`. If `s` is written in braces, [span] and [static] are of the
    module in there: `h` in `module inner = h;`, and not `s`. *)

val in_functor : t -> Source.Span.t -> Source.Diagnostic.t
(** [in_functor static span] is the error for a functor that the `.clmi`
    declares. What it makes has [static], by the definition at [span]. *)

val in_argument : t -> Source.Span.t -> Source.Diagnostic.t
(** [in_argument static span] is the error for the argument of a functor at
    [span], which has [static] where the module type asks for something. It is
    an error also if the body does not use it. *)

val in_body : t -> Source.Span.t -> Source.Diagnostic.t
(** [in_body static span] is the error for a use of [static] at [span] in the
    body of a functor. *)

val through_another_file : t -> Source.Span.t -> Source.Diagnostic.t
(** [through_another_file other span] is the error for a use of [other] at
    [span], in a file that does not include the header itself but another one
    that does: `lib::h::counter`. *)
