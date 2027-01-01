(** Checks every name of the files of a {!Fixture}, as an indexer sees them,
    against the labels of its marks: what each name does with what it stands
    for, and which names are one thing. A client, such as the tests of
    [Semantic.Occurrences], gives the names of each file; this compares, and
    fails with the fixture as it should be.

    {v
    //- /shape.clmi
    int sum(int a, int b);
    //  ^^^ sum decl
    //- /shape.clm
    int sum(int a, int b) { return a + b; }
    //  ^^^ sum def
    //          ^ a local def
    //                 ^ b local def
    //                             ^ a
    //                                 ^ b
    v}

    Each name of the files must have a mark, and the names of one tag are one
    thing, with one moniker. The words of a label ({!Marks}) say:

    {v
    the label        the name                  the moniker of its tag
    ---------------  ------------------------  -------------------------------
    sum              uses it: Uses
    sum decl         declares it: Declares
    sum def          defines it: Defines       global: its place is here
    a local          uses it                   local: only its file names it,
                                               and its file has it once
    def:sum          (a place of another tag)  global: its place is here too
    def:cmp          (for a local tag cmp)     local, defined by this place
    v}

    So a reader sees which name is the same thing as which, and where it is
    defined, without an offset. [local] is on the first name of its tag. A
    moniker of several places, as one of C headers, has a [def:TAG] at each, and
    one that is no name, as the start of the file of a module, has a [|].

    A check that fails prints the fixture as written and as the answers have it,
    as {!Name_checks} does. A name of a moniker that no tag has gets a new tag,
    the word that the name is spelled, or that word and [.2], [.3], and so on.
    So a new fixture can be written with no marks, and then taken from what the
    check prints. *)

(** What a name does with what it stands for. *)
type role =
  | Defines  (** it is where the definition is: [sum def] *)
  | Declares
      (** it is where the declaration is, and the definition is elsewhere:
          [sum decl] *)
  | Uses  (** any other name: [sum] *)

(** What a name stands for, the same for every name of one thing. *)
type moniker =
  | Global of Marks.point list
      (** the places where it is defined, in any file of the fixture *)
  | Local of int
      (** a number in one file: the [Local 0] of two files are two things *)

type occurrence = {
  span : Source.Span.t;  (** the name *)
  role : role;
  moniker : moniker;
  defined_by : Marks.point list option;
      (** for a local that a module has from its module type, as `elem::compare`
          with [elem : Ord], the places where it is defined: the `compare` in
          the braces of `Ord`. [None] for any other name. *)
}

val check :
  ?summary:(Marks.place -> string option) ->
  Fixture.t ->
  diagnostics:Marks.diagnostic list ->
  (Path.t * occurrence list) list ->
  unit
(** [check ?summary fixture ~diagnostics occurrences] compares [occurrences],
    each file of [fixture] that the client looked at with every name in it, and
    [diagnostics], with the labels of [fixture], as above. With [summary], it
    first prints what each tag stands for, as [TAG: SUMMARY], from the summary
    of each of its names ({!Marks.print_summaries}).

    It raises [Invalid_argument] for a label with [decl:TAG], which says nothing
    of the names of a file, for a place that is in no file of [fixture], and for
    a [defined_by] of [Some []], which a label cannot say. *)
