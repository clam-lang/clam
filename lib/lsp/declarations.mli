(** Finds where a file declares its names. A {!Modules.t} has the symbols of
    these and not their places, so the syntax is searched for them. *)

val in_file : Driver.file -> (Symbol.t * Token.t) list
(** [in_file file] is each name that [file] declares at its top level, in order,
    with the token that is the name there. These are functions, variables, types
    and enumerators, but not modules. After each module type that is written in
    braces, and each functor, come those that it declares.

    A function that is declared with `int twice(int n);` and defined further
    down is there twice, with one symbol. *)
