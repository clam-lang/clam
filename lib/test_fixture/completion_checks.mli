(** Checks what is offered where a name is being written against the labels of
    the marks of a {!Fixture}. A client, such as the tests of
    [Semantic.Completion], says what is offered with the cursor at a mark; this
    asks, compares, and fails with the fixture as it should be.

    {v
    //- /shape.clmi
    type Point = struct { int x; int y; };
    int sum(Point* p);
    //- /main.clm
    module shape = #include "shape";
    int f(shape::Point* p) { return shape::su; }
    //             | offers for Point: Point type, sum function
    //                                     ^^ error: cannot find `su` in module `shape`
    //                                       | offers for su: Point type, sum function
    int count = 1;
    //      | offers: nothing
    v}

    {1 Labels}

    The cursor is at the [|]. A label is one of:

    {v
    the label                what it says
    -----------------------  ------------------------------------------------
    offers: ITEMS            all that is offered, to insert at the cursor
    offers for WORD: ITEMS   all that is offered, to put in the place of WORD,
                             which the cursor is in or at the end of
    offers: nothing          nothing is offered
    error: MESSAGE           a diagnostic, as in Marks
    v}

    An item is the text that is inserted and then its kind, as [Point type], and
    there is a comma between two items. Their order does not count.

    {1 What a check says}

    If an answer is not what the labels say, or the diagnostics differ, the
    check prints the fixture as it was written and as the answers have it, where
    the items are in the order of their text, and raises [Failure]. So a new
    fixture can be written with [offers: nothing] at each question, and taken
    from what the check prints. *)

type item = {
  inserted : string;  (** as it goes into the text: `` `type` `` in backticks *)
  kind : string;  (** the words that the client has for it: `module type` *)
}

type answer = {
  replaces : Source.Span.t;  (** the word, or the empty span at the cursor *)
  items : item list;  (** not empty *)
}

val check :
  Fixture.t ->
  diagnostics:Marks.diagnostic list ->
  (Marks.point -> answer option) ->
  unit
(** [check fixture ~diagnostics complete] asks [complete] at each question of
    [fixture], and compares the answers, which are [None] where nothing is
    offered, and [diagnostics] with its labels, as above. It raises
    [Invalid_argument] for a label that is not one of the above, and [Failure]
    for an answer whose [replaces] the cursor is not in or at an end of. *)
