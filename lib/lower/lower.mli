(** Turns a checked module into Core, the small language that the backends read.

    {v
    source -> tokens -> tree -> names -> checked module -> Core -> Core -> C
                                         Typed.t        ^       ^
                                                        |       |
                                                      Lower    Mono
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
    the order of the statements says so.

    {1 What is left for Mono}

    After `module s : Shape = shape;`, `s::sum` is really `shape::sum`. {!run}
    does not look at that: it uses the symbol of `s::sum` like that of any other
    function of a Clam module. {!Mono} puts `shape::sum` in its place, and gets
    from {!realized} what to put where.

    The body of a functor is Core of its own ({!functors}), as there is only
    code for it where the functor is applied. *)

val realized : Interface.t -> Mono.Realized.t
(** [realized interface] is what each thing that a module type gives a module
    stands for, for {!Mono.run}. It is the [realized] of [interface], with types
    and names of Core for those of the program:

    {v
    in the Interface.t                   for Mono
    s::Item  is  int                     Integer int
    s::sum   is  the symbol shape::sum
      if that is written in Clam         Clam_symbol
      if it is C's                       C_global, with its header if it has one
    v}

    It raises if [interface] has no declaration for a function or a variable
    that another one stands for. *)

val application :
  Interface.t -> Interface.application -> Mono.Instance.application
(** [application interface applied] is what {!Mono} needs to know of [applied],
    with the types and names of Core. [interface] has the declarations of what
    the arguments of [applied] have. *)

val run :
  symbols:Symbol.Supply.t ->
  interface:Interface.t ->
  file:Path.t ->
  text:string ->
  Typed.t ->
  Core.t
(** [run ~symbols ~interface ~file ~text typed] is the module [typed] in Core,
    without the bodies of its functors. [symbols] gives new symbols of the
    module. [interface] has the declarations that the module sees, its own and
    those it includes. A struct in a module type is not in the result, as no
    value has it for a type: only a module of that module type has values.
    [file] and [text] are the source, which the message of a failed check gives
    a position in.

    The module must have no errors: this raises on [Typed.Invalid]. *)

val functors :
  symbols:Symbol.Supply.t ->
  interface:Interface.t ->
  file:Path.t ->
  text:string ->
  Typed.t ->
  is_applied:(Symbol.Application.functor_ -> bool) ->
  (Symbol.Application.functor_ * Core.t) list
(** [functors ~symbols ~interface ~file ~text typed ~is_applied] is the body of
    each functor of the module [typed] that [is_applied] is true for, as the
    Core of a module. The other arguments are as for {!run}. What a body has of
    a parameter is in it by its name there, as an [Abstract] `elem::Key` and a
    call of `elem::compare`. {!Mono.Instance} makes the code of an application
    from it. *)
