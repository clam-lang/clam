(** Rejects a functor that would have another copy of a C variable than the
    module that applies it.

    {v
    // counter.h
    static int counter = 5;

    // main.clm
    module type Counts { int counter; }

    module bump(by : Counts) {
        int up() { by::counter += 1; return by::counter; }
    }

    module a = bump(h);          h is the module of counter.h
    v}

    The code of `a` is in another C file than that of `main` ([Mono.together]).
    Both include `counter.h`, so each has a `counter`, and `a::up` does not
    change the one that `main` reads. What a functor should do then is not
    decided, and this has the errors for it. A variable that is `const` all
    through has the same value in each copy, though not the same address, and is
    accepted.

    There are three places that can tell:

    {v
    Interface    an argument, where the module type names the variable
    Check        the body of a functor that uses the variable itself
    the driver   the code of an application, for a variable that is reached
                 through a module of which only `Mono` knows what it is
    v}

    The first is an error also if the body does not use the variable. The last
    is one only if it does. *)

val in_argument :
  name:string -> static:string -> Source.Span.t -> Source.Diagnostic.t
(** [in_argument ~name ~static span] is the error for the argument at [span],
    whose [name] is asked for by the module type and has the state [static]. The
    two differ for a macro, as for `#define NEXT (counter + 1)`. *)

val in_body :
  name:string -> static:string -> Source.Span.t -> Source.Diagnostic.t
(** [in_body ~name ~static span] is the error for a use of [name] at [span] in
    the body of a functor. *)

val in_code_of :
  functor_:string ->
  name:string ->
  static:string ->
  Source.Span.t ->
  Source.Diagnostic.t
(** [in_code_of ~functor_ ~name ~static span] is the error for the application
    at [span], whose code uses [name]. *)
