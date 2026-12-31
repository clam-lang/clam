(** The errors for a program that would have another copy of something of a C
    header than it seems to.

    {v
    // counter.h
    static int counter = 5;
    static int next(void) { static int n; return ++n; }
    v}

    Each C file that includes `counter.h` has its own `counter`, and its own
    `next`. In Clam, the same one can get into two C files in two ways without a
    header in sight:

    {v
    // main.clm
    module type Counts { int counter; }

    module bump(by : Counts) {
        int up() { by::counter += 1; return by::counter; }
    }

    module a = bump(h);          the code of `a` is in another C file than
                                 that of `main` (Mono.together)

    // lib.clmi
    module s : Counts;           whoever includes `lib` reads a copy of its
                                 own, and `lib.clm` changes another
    // lib.clm
    module s = h;
    v}

    `lib/c_headers/own_copies.mli` says what counts. A variable that is `const`
    all through has the same value in each copy, though not the same address,
    and is accepted. So is a `static inline` function.

    [Interface] finds the arguments and what a `.clm` defines, and [Check] the
    names in the body of a functor. Both ask {!Interface.real_value} first, as
    `own::counter` is one of a header after `module own : Counts = h;`. No later
    phase has to look: what a `.clmi` keeps to itself is checked in its `.clm`.
*)

type t = {
  path : string list;  (** the modules that it is in, [[ "inner" ]] *)
  name : string;  (** what the module type or the program calls it *)
  static : C_include.static;
      (** what each C file has its own of. It has another name than [name] for a
          pointer to it, or for a macro such as `#define NEXT (counter + 1)`. *)
}
(** A function or a variable `inner::counter` that stands for one of a header.
*)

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
