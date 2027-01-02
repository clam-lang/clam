(** Finds which definition each name in a function body stands for.

    `Modules` has the names of the top level. This adds the parameters, the
    local variables and the local types, and looks up every use of a name:

    {v
    int x; int f(int a) { int x = a; { int x = x; } return x; }
        |            |        |   |        |   |           |
        4            17       26  30       39  43          55
    v}

    A name is known by the offset that it starts at, as the same text can stand
    for several things. Each definition gets a symbol, and each use is given the
    one that it finds. The three `x` that are declared are three symbols:

    {v
    offset
    17   defines a#2         the parameter
    26   defines x#3         the outer local
    30   uses a#2
    39   defines x#4         the inner local
    43   uses x#4            itself: as in C, it is in scope in its initializer,
                             and `Check` then finds that it has no value
    55   uses x#3            the inner block is over
    v}

    The numbers go on after the top level, where the first `x` is [x#0] and `f`
    is [f#1].

    {1 Where a name is looked for}

    From the innermost block out, then at the top level as [Modules.lookup]
    does. A name that hides another is not an error, but two in one block are,
    and the parameters are in the same block as the function's body:

    {v
    int f(int n) {
        int n = 1;      error: the name `n` is declared multiple times
        return n;
    }
    v}

    Each case of a `switch` is a scope of its own. In C it is not, so where C
    would find a name of an earlier case, this is an error:

    {v
    int f(int n) {
        switch (n) {
            case 0:
                int x = 1;
                return x;
            default:
                return x;       error: cannot use `x` from another case of the
        }                       `switch`
    }
    v}

    {1 What is left to others}

    The `width` in `size.width` and the `.circle` in `case .circle(r):` can be
    found only when the type of `size` is known, so `Check` looks them up. The
    types that are written at the top level are looked up by `Interface`, and so
    are the constants in them, through {!in_initializer}.

    `Interface` also reports what is wrong in the other expressions that it
    evaluates: the initializer of a `constexpr` constant, and an index that the
    length of a `T[*]` is counted from. {!run} finds their names too, but does
    not report them again:

    {v
    constexpr int LIMIT = MISSING + 1;      reported by Interface only
    int[*] xs = { [MISSING] = 1, 2 };       so is this
    v} *)

type t
(** What the names in the functions and initializers of a file stand for. *)

val run :
  loaded:Modules.Loaded.t ->
  Modules.t ->
  Ast.file ->
  t * Source.Diagnostic.t list
(** [run ~loaded m file] looks up the names in the bodies and the initializers
    of [file], the `.clm` of the module [m], and gives what there is to report,
    but for what `Interface` reports. [m] is as {!Modules.of_implementation}
    gives it for the same [file], and [loaded] has the files that it reaches. *)

val constexpr_functions :
  loaded:Modules.Loaded.t ->
  Modules.t ->
  Symbol.Body_id.origin ->
  Ast.file ->
  t * Source.Diagnostic.t list
(** [constexpr_functions ~loaded m origin file] is what {!run} gives, but only
    for the `constexpr` functions of [file], the [origin] file of [m], outside
    of its functors. It is for a module that is included, as a constant that it
    declares can call one of them:

    {v
    constexpr int twice(int n) { return 2 * n; }    looked up
    int plain(int n) { return n; }                  not looked up

    module cell(elem : Any) {
        int four = twice(2);                        not looked up
    }
    v} *)

val functors :
  loaded:Modules.Loaded.t ->
  Modules.t ->
  Ast.file ->
  after:t ->
  t * Source.Diagnostic.t list
(** [functors ~loaded m file ~after] is [after] with what the names in the
    bodies of the functors in [file] stand for, and what there is to report
    about those. [after] is what {!constexpr_functions} gave for [m] and [file],
    and the numbers of the symbols go on after the ones in it. In the example
    above, `twice(2)` is looked up now. *)

val in_initializer :
  loaded:Modules.Loaded.t ->
  Modules.t ->
  Symbol.Body_id.origin ->
  Ast.expr ->
  t * Source.Diagnostic.t list
(** [in_initializer ~loaded m origin e] looks up the names in [e], an expression
    at the top level of the [origin] file of the module [m], as the [LIMIT / 2]
    of [constexpr int HALF = LIMIT / 2;], or the length of an array in a type
    there. It finds what {!run} would find there. *)

val definition : Token.t -> t -> Symbol.t option
(** [definition token t] is the symbol of the variable, parameter, type or
    enumerator that is declared in a function with [token] as its name. It is
    [None] for any other token, also for a name that is declared at the top
    level, which is in the [Modules.t]. *)

val use : Ast.path -> t -> Symbol.t option
(** [use path t] is what [path] in a function body or an initializer stands for.
    It is [None] when what is wrong has been reported. *)

val names : t -> Named.name list
(** [names t] is each name that declares a variable, a parameter, a type or an
    enumerator in a function, each path of one name that uses one, and the names
    of each path that is looked up in the module, with what they stand for, in
    no order. For `shape::sum(p)` in a function, that is `shape`, which uses the
    module, `sum`, which uses the function, and `p`, which uses the parameter.
    It is for an editor ([Named.of_names]). A compile keeps only a cons and a
    small record for each such name, and a cons for each path, and the
    [Named.name]s are made when this is called. *)

val next_index : t -> int
(** [next_index t] is the first index that no symbol of the module has, at its
    top level or in a function. *)

val origin : t -> Symbol.Body_id.origin
(** [origin t] is which file of the module the names are in. *)

val pp : Format.formatter -> t -> unit
(** [pp ppf t] writes every definition and use, by position, for tests:

    {v
    17 defines main:a#2
    30 uses main:a#2
    v} *)
