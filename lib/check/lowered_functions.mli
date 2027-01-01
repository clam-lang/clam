(** The `constexpr` functions of a file in Core, for the constants of the files
    that include it.

    {v
    // table.clm
    constexpr int twice(int n) { return n * 2; }
    constexpr int cells(int n) { return twice(n) + 1; }
    int plain(int n) { return n; }

    // main.clm
    module table = #include "table";
    int[table::cells(2)] xs = {};       an int[5]
    v}

    `main` has nothing of the text of `table.clm`. What the check of `table`
    found in `cells` and `twice` is a part of what `table` gives to those that
    include it, as a module with no `.clmi` is its own interface. With a
    `table.clmi`, they are the functions that it defines, and `table.clm` calls
    them in this way too. Here each of these functions is lowered with the types
    that `table` knows, so what comes out does not depend on which file asks.
    That is done when the first evaluation calls the function, and once for all
    the files that do:

    {v
    cells    lowered for the length of `xs`
    twice    lowered as the evaluation of `cells` calls it
    v} *)

type t

val create :
  path:Path.t ->
  text:string ->
  symbols:Symbol.Supply.t ->
  Interface.t ->
  Typed.fn Symbol.Map.t ->
  t
(** [create ~path ~text ~symbols types functions] is for [functions], those of
    the file at [path] with this [text] that were checked and have no errors.
    [types] are the types of that file and of all that it reaches, and [symbols]
    is for the symbols that [Lower] makes in its module. *)

val find : t -> Symbol.t -> Core_eval.function_
(** [find t symbol] is the function [symbol], ready to run. It raises if
    {!create} was not given it. *)

val extension : t -> string
(** [extension t] is that of the file the functions are in: `clm`, or `clmi` for
    those that an interface defines. *)

val position : t -> Source.Span.t -> Source.Lines.position
(** [position t span] is the line and the column in the file where [span]
    starts, for a message in another file. *)
