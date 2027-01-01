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
    stands for, for {!Mono.run}, and each abstract type of a `.clmi`. It is the
    [realized] of [interface], with types and names of Core for those of the
    program:

    {v
    in the Interface.t                   for Mono
    s::Item  is  int                     Integer int
    s::sum   is  the symbol shape::sum
      if that is written in Clam         Clam_symbol
      if it is C's                       C_global, with its header if it has one
    v}

    It raises if [interface] has no declaration for a function or a variable
    that another one stands for. *)

val declaration : Symbol.t -> Interface.value -> Core.import
(** [declaration symbol value] is what the C of a module that uses the function
    or variable [symbol], declared as [value], says of it. It raises for a
    constant, which nothing declares. *)

type inherited
(** The functions that the `.clmi` of a module defines, in Core. *)

val nothing_inherited : inherited
(** [nothing_inherited] is for a module that has no `.clmi`. *)

val inherited :
  symbols:Symbol.Supply.t ->
  interface:Interface.t ->
  real:Ty.substitution ->
  file:Path.t ->
  text:string ->
  Typed.fn list ->
  inherited
(** [inherited ~symbols ~interface ~real ~file ~text functions] is [functions],
    the `constexpr` functions that the `.clmi` at [file] with this [text]
    defines. [interface] has the types that the `.clmi` knows, and [real] what
    the `.clm` puts for them, as in {!with_types}. [symbols] is as for {!run}.
*)

val run :
  symbols:Symbol.Supply.t ->
  interface:Interface.t ->
  file:Path.t ->
  text:string ->
  inherited:inherited ->
  Typed.t ->
  Core.t
(** [run ~symbols ~interface ~file ~text ~inherited typed] is the module [typed]
    in Core, without the bodies of its functors. What its interface defines,
    [inherited], is a part of it, as every other module only declares that:

    {v
    // table.clmi
    constexpr int rows(int n) { return n * 2; }

    // table.clm
    int columns(int n) { return rows(n) + 1; }

    the Core of `table` has `rows` and `columns`
    v}

    [symbols] gives new symbols of the module. [interface] has the declarations
    that the module sees, its own and those it includes. A struct in a module
    type is not in the result, as no value has it for a type: only a module of
    that module type has values. [file] and [text] are the source, which the
    message of a failed check gives a position in.

    The module must have no errors: this raises on [Typed.Invalid]. *)

val functors :
  symbols:Symbol.Supply.t ->
  interface:Interface.t ->
  file:Path.t ->
  text:string ->
  Typed.t ->
  (Symbol.Application.functor_ * Core.t Lazy.t) list
(** [functors ~symbols ~interface ~file ~text typed] is the body of each functor
    of the module [typed], as the Core of a module. It is lazy, as most programs
    apply few of them. The arguments are as for {!run}. What a body has of a
    parameter is in it by its name there, as an [Abstract] `elem::Key` and a
    call of `elem::compare`. {!Mono.run} makes the code of an application from
    it. *)

type alone = {
  fn : Core.fn;
  declared_const : Core.local list;
      (** the variables of [fn] that the program declares `const`, which are not
          `const` in Core, as they get their first value by an assignment *)
}
(** A function lowered by itself, with what is needed to run it. *)

val function_alone :
  symbols:Symbol.Supply.t ->
  value:(Symbol.t -> Interface.value option) ->
  structs:Ty.structs ->
  is_assignable:(Ty.slot -> bool) ->
  file:Path.t ->
  lines:Source.Lines.t ->
  Typed.fn ->
  alone
(** [function_alone ~symbols ~value ~structs ~is_assignable ~file ~lines fn] is
    the function [fn] in Core, before the rest of its module is checked. `Check`
    asks for it to run a `constexpr` function where a constant is needed:

    {v
    constexpr int twice(int n) { return n * 2; }
    int four = twice(2);      twice is checked, lowered alone and run here
    v}

    [value] gives the declaration of each function, variable and constant that
    the module sees. [structs] has the struct, union and enum union of every
    value in [fn], and [is_assignable] is [Value_facts.is_assignable] for them.
    One that [fn] only has a pointer to can be left out. The result does not
    have them: {!body_alone} gives one when it is needed. [lines] are those of
    the text of [file]. The other arguments are as for {!run}. A function makes
    no variable of its module, as a slice literal in it has a local array, so
    the result has none.

    [fn] must have no errors: this raises on [Typed.Invalid]. *)

val with_types : Ty.substitution -> Core.fn -> Core.fn
(** [with_types types f] is the function [f] with the types of [types] in the
    place of the abstract ones and the structs in it. It is for a function that
    was lowered for a file that knows less about them:

    {v
    // table.clmi
    type Key;
    constexpr bool is_none(Key*? key) { return key == nullptr; }

    // table.clm
    type Key = int;            here `is_none` has an `int*?`
    v}

    It raises on an [Error] in [types]. *)

val body_alone : Ty.body -> Core.body
(** [body_alone body] is the members of a struct, a union or an enum union in
    Core, for a function of {!function_alone}. It is not the whole declaration,
    which needs every struct of the module, to number those of one name.

    {v
    type Line = struct { Point from; Point to; };      struct { Point; Point; }
    v}

    It raises on an [Error] in [body]. *)
