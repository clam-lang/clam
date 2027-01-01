(** A field that makes OCaml's own [=], [<>] and [compare] raise for the value
    that it is in, and for all that has such a value in it: a record, a list, an
    option.

    It is for a type of which OCaml's comparison is a mistake that no test would
    see otherwise. {!Symbol.Application.t} is one:

    {v
    module m0 = pair(ints, ints);
    module m1 = pair(m0, m0);      `m0` is twice in it
    module m2 = pair(m1, m1);      and here it is four times
    v}

    In memory each is there once. [Symbol.Application.compare] looks at a digest
    and takes one step. OCaml's [=] goes through `m40` as if it was written out,
    which never ends. It gives the right answer for `m3`, so a test with a small
    program passes.

    With this as the first field, [=] raises
    [Invalid_argument "compare: abstract value"] for the `m0` too.

    What it does not find:

    - Two values that differ before OCaml gets to the field, as an [int] and a
      struct do. That is quick.
    - [compare a a] of one value in memory, which is 0 at once.
    - [Hashtbl.hash], which looks at a few parts only, and skips this one.

    A closure in the field would do the same, and then [Marshal] raises too.
    What was made of an interface has to work with that ([Interface_artifact]).
*)

type t

val make : unit -> t
(** [make ()] is a new one, and each record needs its own: OCaml's [compare]
    takes one value in memory as equal to itself, and goes on to the next field.
    [Marshal] can write it, and read it in another process. *)
