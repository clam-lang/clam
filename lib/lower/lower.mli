val realized : Interface.t -> Mono.realized
(** What {!Mono} is to put in the place of what a module type gives a module. *)

(** Turns a checked module into Core, the small language that the backends read.

    {v
    source -> tokens -> tree -> names -> checked module -> Core -> C
                                         Typed.t        ^  Core.t
                                                        |
                                                      Lower
    v}

    The checked module still has the shape of the program: expressions inside
    one another, `for`, `&&`, `+=`. Core has none of that. It has statements
    that do one step each, and one kind of loop:

    {v
    int sum(int[] xs) {                 int sum(int[] xs) {
        int total = 0;                    int total;
        size_t i = 0;                     total = 0;
        while (i < xs.len) {              unsigned long i;
            total += xs[i];               i = 0;
            i++;                          l3: loop {
        }                                   bool %5 = i < xs.len;
        return total;                       if (%5) {} else { break l3; }
    }                                       unsigned long %6 =
                                                #check_index(i, xs.len);
                                            total = total + xs.ptr[%6];
                                            i = i + 1;
                                          }
                                          return total;
                                        }
    v}

    `clamc --emit-core FILE` prints the Core of a file. The names with a `%` are
    temporaries, each of which has the result of one step, and `l3` is a label
    that a `break` names. What starts with a `#` is checked when the program
    runs.

    Operands are evaluated from left to right, which C does not promise. In Core
    the order of the statements says so. *)

val run :
  interface:Interface.t -> file:Path.t -> text:string -> Typed.t -> Core.t
(** [run ~interface ~file ~text typed] is the module [typed] in Core.
    [interface] has the declarations that the module sees, its own and those it
    includes. [file] and [text] are the source, which the message of a failed
    check gives a position in.

    The module must have no errors: this raises on [Typed.Invalid]. *)
