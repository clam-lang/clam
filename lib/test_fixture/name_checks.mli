(** Checks the answers of the queries about names, which an editor asks, against
    the labels of the marks of a {!Fixture}. A client of the queries, such as
    the tests of [Semantic] or of the language server, says how it answers each;
    this asks, compares, and fails with the fixture as it should be.

    {v
    //- /shape.clmi
    type Point = struct { int x; int y; };
    //   ^^^^^ Point decl def
    int sum(Point* p);
    //  ^^^ sum decl
    //- /shape.clm
    int sum(Point* p) { return p.x + p.y; }
    //  ^^^ sum def
    //- /main.clm
    module shape = #include "shape";
    int area(shape::Point* p) { return shape::sum(p); }
    //              ^^^^^ Point
    //                                        ^^^ sum
    v}

    {1 Labels}

    The words of a label are those of {!Marks}, but for [local], which only
    {!Occurrence_checks} checks. The first word is a {e tag}, a word that the
    test makes up, as [sum] or [elem::Key]. The names that have one tag are the
    same thing: each is in the highlights of the others in its file, and in the
    references of all of them. Each name with a tag in a file that is open is
    also a question: every query of the check is asked at its start. A [|] with
    a tag asks at a place that is no name, as the [(] after `twice`, or the
    keyword `return`.

    The words after the tag say where the questions of a tag go:

    {v
    the word   the place is                      for the query
    ---------  --------------------------------  ----------------------
    decl       the declaration of its own tag     Targets Declaration
    def        the definition of its own tag      Targets Definition
    decl:TAG   the declaration of TAG             Targets Declaration
    def:TAG    the definition of TAG              Targets Definition
    v}

    A place that is no name of a tag has a label with no tag, as [def:shape] at
    the start of the file that `shape` includes. A name that is the declaration
    or the definition of its own tag is what the references without the
    declarations leave out.

    A label [error: MESSAGE] or [warning: MESSAGE] is a diagnostic, with its
    message on one line.

    {1 What a check says}

    Each question must get exactly the places that the labels say, and the
    fixture exactly the diagnostics that it has. If not, the check prints the
    fixture as it was written and as the answers would have it, and raises
    [Failure]. In the second, the tags whose questions got something else are
    written again from the answers:
    - A tag whose questions got different answers is split into [TAG], [TAG.2],
      and so on. Highlights are compared in one file only.
    - A name in the answers of two tags has both, as [TAG/OTHER].
    - A name that is not in its own highlights or references is asked with a [|]
      at its start.
    - A name that the references without the declarations leave out gets [def],
      if it has neither [decl] nor [def].

    So a new fixture can be written with its questions only, and then taken from
    what the check prints. *)

(** The two goals of {!Targets}. *)
type goal = Marks.goal = Declaration | Definition

type place = Marks.place = {
  path : Path.t;  (** from the directory of the fixture *)
  span : Source.Span.t;
}

type question = Marks.point = {
  path : Path.t;  (** of a file that is open, from the directory *)
  offset : Source.Offset.t;
}

type diagnostic = Marks.diagnostic = {
  place : place;
  severity : Source.Diagnostic.severity;
  message : string;
}

(** A query, with how the client answers it. *)
type query =
  | Targets of goal * (question -> place list)
      (** where the name is declared, or defined, as [decl] and [def] say *)
  | Highlights of (question -> place list)
      (** the names in its file that are the same thing: those of its tag in
          that file *)
  | Name_at of (question -> place option)
      (** the name at the question, or the one that ends there: a name of its
          tag in its file that starts at or before the question, and ends at or
          after it. So a [|] just after `copy`, with the tag of `copy`, asks
          what an editor finds with its cursor after a word that was just typed.
      *)
  | References of {
      including_declarations : question -> place list;
      excluding_declarations : question -> place list;
    }
      (** the names in every file that are the same thing, with and without
          those that declare or define it: those of its tag *)
  | Summaries of (question -> string option)
      (** what the name stands for, which the labels do not say. It is printed
          as [TAG: SUMMARY] for each tag, or with the line of each question, if
          they differ. *)

val check : Fixture.t -> diagnostics:diagnostic list -> query list -> unit
(** [check fixture ~diagnostics queries] asks each query of [queries] at each
    question of [fixture], and compares the answers and [diagnostics] with its
    labels, as above. It raises [Invalid_argument] for a label with a word that
    is not one of the above, and for an answer that is in a file that is not in
    [fixture]. *)
