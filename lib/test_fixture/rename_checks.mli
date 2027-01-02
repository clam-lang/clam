(** Checks the names that a rename changes against the labels of the marks of a
    {!Fixture}. A client, such as the tests of [Semantic.Rename], says what a
    rename at each question changes; this asks, compares, and fails with the
    fixture as it should be.

    {v
    //- /main.clm
    module type Ord { type Key; int compare(Key a, Key b); }
    //                              ^^^^^^^ compare
    module ints {
        type Key = int;
        int compare(int a, int b) { return a - b; }
    //      ^^^^^^^ compare
    }
    module s : Ord = ints;
    int main() { return s::compare(1, 1); }
    //  ^^^^ refused: cannot rename `main`, ...
    //                     ^^^^^^^ compare
    v}

    {1 Labels}

    A label is one of:

    {v
    the label          what it says
    -----------------  ---------------------------------------------------
    TAG                a name of the set TAG: a rename of any name of it
                       changes exactly the names of TAG, in all files
    refused: MESSAGE   a rename here is refused, with MESSAGE
    error: MESSAGE     a diagnostic, as in Marks
    v}

    Each name with a tag, and each [refused:], in a file that is open, is a
    question. A tag is a word that the test makes up, as for {!Marks}, and has
    no [decl], [def] or [local].

    {1 What a check says}

    If an answer is not what the labels say, or the diagnostics differ, the
    check prints the fixture as it was written and as the answers have it, and
    raises [Failure]. In the second, each name of a renamed set has the tag of
    the questions that got it. Questions of one tag that got different sets are
    split into [TAG], [TAG.2], and so on, and a name in two sets has both, as
    [TAG/OTHER]. A refusal is a [refused:] at the question. So a new fixture can
    be written with its questions only, and taken from what the check prints. *)

(** What a rename at a question does. *)
type answer =
  | Renamed of Marks.place list  (** the names that it changes, in any order *)
  | Refused of string  (** the message of the refusal *)

val check :
  Fixture.t ->
  diagnostics:Marks.diagnostic list ->
  (Marks.point -> answer) ->
  unit
(** [check fixture ~diagnostics rename] asks [rename] at each question of
    [fixture], and compares the answers and [diagnostics] with its labels, as
    above. It raises [Invalid_argument] for a label with a word that is not one
    of the above. *)
