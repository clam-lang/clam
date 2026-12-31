(** Finds where a file declares its names. A {!Modules.t} has the symbols of
    these and not their places, so the syntax is searched for them. *)

val in_file : Driver.file -> (Symbol.t * Token.t) list
(** [in_file file] is each name that [file] declares outside of functions, with
    the token that is the name there. These are functions, variables, types and
    enumerators, but not modules. Those at the top level come first, with those
    of its module types that are written in braces. Then come those of each
    module that is written in the file, and of each functor.

    A function that is declared with `int twice(int n);` and defined further
    down is there twice, with one symbol. *)
