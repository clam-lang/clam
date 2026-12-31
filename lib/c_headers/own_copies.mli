(** Finds what each C file has its own of, so that two files that use it would
    mix two things up.

    {v
    // counter.h
    static int counter = 5;
    static int next(void) { static int n; return ++n; }
    v}

    After `#include "counter.h"` in two C files, there are two variables and two
    functions. What one file adds to `counter`, the other does not see, and each
    `next` counts for itself. {!C_include.entity} has the name of such a thing,
    so that the compiler can tell when a program would mix them up.

    {v
    static int counter = 5;                   counter
    static const int limit = 5;               none: each copy has this value
    static const int size = sizeof(counter);  none: this does not read `counter`
    int shared;                               none: there is only one
    static int* const at = &counter;          counter: each `at` has another
    static int* const own = (int[]){ 1 };     own: the array has no name
    #define NEXT (counter + 1)                counter

    static int next(void) { ... }             next
    static inline int one(void) { ... }       none
    static int ( *const step)(void) = next;   next
    #define STEP next()                       next
    v}

    A function goes by its declaration alone, and is not looked into. A plain
    `static` one counts also if it only adds two numbers, and a `static inline`
    one does not if it has a `static` variable inside. *)

type t
(** What is known of the headers of one import. It is changed as more is asked
    for, so that a table that many others use is looked at once. *)

val create : 'unit Clang.cursor list -> t
(** [create declarations] is for the headers with the [declarations] at their
    top level. *)

val of_function : t -> 'unit Clang.cursor -> C_include.static option
(** [of_function t function_] is [function_] itself if it is `static` and not
    `inline`, as C has it: `inline` can be on any of its declarations, and
    `static` on the first alone. *)

val of_variable : t -> 'unit Clang.cursor -> C_include.static option
(** [of_variable t variable] is what each C file has its own of, if a use of
    [variable] reaches it: [variable] itself if it can change, or what its
    initializer has the address of. *)

val of_macro : t -> 'unit Clang.cursor -> C_include.static option
(** [of_macro t probe] is the same for a macro that is evaluated where it is
    used. [probe] is a variable that has the macro as its initializer. *)
