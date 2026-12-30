(** Finds what a header has a changeable copy of in each C file.

    {v
    // counter.h
    static int counter = 5;
    v}

    After `#include "counter.h"` in two C files, there are two variables. What
    one file adds to `counter`, the other does not see. {!C_include.entity} has
    the name of such a variable, so that the compiler can tell when a program
    would mix two of them up.

    {v
    static int counter = 5;                   counter
    static const int limit = 5;               none: each copy has this value
    static const int size = sizeof(counter);  none: this does not read `counter`
    int shared;                               none: there is only one
    static int* const at = &counter;          counter: each `at` has another
    static int* const own = (int[]){ 1 };     own: the array has no name
    #define NEXT (counter + 1)                counter
    v}

    A function is not looked into. It can have such a variable inside, or use
    one of the header. *)

type t
(** What was found so far in the headers of one import. It is changed as more is
    asked for, so that a table that many others use is looked at once. *)

val create : unit -> t

val of_variable : t -> 'unit Clang.cursor -> string option
(** [of_variable t variable] is the variable that each C file has its own of, if
    a use of [variable] reaches one that can change: [variable] itself, or one
    that its initializer has the address of. *)

val of_macro : t -> 'unit Clang.cursor -> string option
(** [of_macro t probe] is the same for a macro that is evaluated where it is
    used. [probe] is a variable that has the macro as its initializer. *)
