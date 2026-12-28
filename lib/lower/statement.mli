(** Turns the statements of a function into those of Core, which has one kind of
    loop, and blocks that a `break` leaves by their label. `for`, `while`,
    `continue`, `else if` and a `switch` that falls through are all made of
    these.

    {v
    int odds(int n) {                       int odds(int n) {
        int total = 0;                        int total;
                                              total = 0;
                                              {
        for (int i = 0; i < n; i++) {           int i;
                                                i = 0;
                                                l3: loop {
                                                  bool %5 = i < n;
                                                  if (%5) {}
                                                  else { break l3; }
                                                  l4: {
            if (i % 2 == 0) {                       int %7 = i % 2;
                                                    bool %8 = %7 == 0;
                continue;                           if (%8) { break l4; }
            }
            total += i;                             total = total + i;
                                                  }
        }                                         i = i + 1;
                                                }
                                              }
        return total;                         return total;
    }                                       }
    v}

    A `break` of the program would be `break l3`, which leaves the loop. `l4` is
    around the body alone, so a `continue` leaves the body and the step `i++`
    still runs. *)

val body : State.t -> Typed.stmt list -> Core.stmt list
(** [body st stmts] is [stmts], all the statements of a function, in Core. The
    parameters must have been given their locals with [State.bind] before. *)
