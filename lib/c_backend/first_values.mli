(** Gives a variable that C can't assign to its value where it is declared.

    In Core, a variable is declared and then gets its first value from an
    assignment. C can't assign to a struct with a `const` member. For the
    structs of Clam the C leaves that `const` out, but a struct of a header is
    what the header says:

    {v
    // fixed.h
    struct fixed { const int id; int uses; };
    v}

    {v
    fixed::fixed f = { 1, 2 };

    struct fixed f;               f = (struct fixed){1, 2};        Core
    struct fixed f = (struct fixed){1, 2};                         after this
    v}

    {1 A variable with two first values}

    `c ? a : b` is one variable that gets its value in two places. Then each
    place declares its own, and a pointer remembers which:

    {v
    struct fixed %3;                     struct fixed* %7;
    if (c) {                             l1: {
      %3 = a;                              l2: {
    } else {                                 if (c) {} else { break l2; }
      %3 = b;                                struct fixed %8 = a;
    }                                        %7 = &%8;
    f(%3);                                   break l1;
                                           }
                                           struct fixed %9 = b;
                                           %7 = &%9;
                                         }
                                         f( *%7);
    v}

    The two are in no braces in the C, as a labelled block has none. So they
    last as long as the variable that they stand for. *)

val declare_with_value :
  is_assignable:(Core.ty -> bool) -> Core.stmt list -> Core.stmt list
(** [declare_with_value ~is_assignable body] is the [body] of a function where
    no variable is assigned to as a whole, if [is_assignable] is [false] for its
    type. *)
