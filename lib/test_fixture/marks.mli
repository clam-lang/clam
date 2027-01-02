(** What the labels of the marks of a {!Fixture} say, in the words that
    {!Name_checks} and {!Occurrence_checks} share, and how a check that fails
    shows the fixture as the answers have it.

    {v
    //- /shape.clmi
    type Point = struct { int x; int y; };
    //   ^^^^^ Point decl def
    //- /main.clm
    module shape = #include "shape";
    int first(shape::Point p) {
    //               ^^^^^ Point
        return p.x +;
    //              ^ error: expected an expression, found `;`
    }
    v}

    A label is a diagnostic, [error: MESSAGE] or [warning: MESSAGE], or it is
    about a name: a tag and then words.

    {v
    the word   what it says of the name or the place
    ---------  -------------------------------------------------
    TAG        a word that the test makes up, first: the names
               of one tag are the same thing. It can have [::]
               in it, as [elem::Key].
    decl       it is the declaration of its own tag
    def        it is the definition of its own tag
    decl:TAG   it is the declaration of TAG
    def:TAG    it is the definition of TAG
    local      its tag is what only its file can name
    v}

    Each check says what it does with them, and rejects a word that it does not
    check. *)

type place = {
  path : Path.t;  (** from the directory of the fixture *)
  span : Source.Span.t;
}

val compare_place : place -> place -> int

module Place_map : Map.S with type key = place

type point = {
  path : Path.t;  (** from the directory of the fixture *)
  offset : Source.Offset.t;
}
(** A place between two bytes. *)

val compare_point : point -> point -> int

module Point_map : Map.S with type key = point

type diagnostic = {
  place : place;
  severity : Source.Diagnostic.severity;
  message : string;
}

(** The two goals of a target. *)
type goal = Declaration | Definition

type target = { goal : goal; of_tag : string }
(** [def:TAG] is [{ goal = Definition; of_tag = "TAG" }], and [def] the same
    with the tag of its own label. *)

val compare_target : target -> target -> int

module Targets : Set.S with type elt = target

type name_label = { tags : String.Set.t; targets : Targets.t; local : bool }
(** What the label of a name says, or of a place that is no name. A fixture
    gives a place one tag at most, and the answers can give it more, which are
    written [TAG/OTHER]. A place that is no name has no tag. *)

val no_label : name_label
(** [no_label] says nothing: no tag, no target, and not [local]. *)

val merge_labels : name_label -> name_label -> name_label
(** [merge_labels a b] says what [a] and [b] say. *)

val labels : Fixture.t -> name_label Place_map.t * diagnostic list
(** [labels fixture] is what the marks of [fixture] say: the label of each place
    that a mark about a name points at, with the labels of two marks at one
    place merged, and the diagnostics of the others. It raises
    [Invalid_argument] for a label with a word that is not one of the above, or
    [decl] or [def] with no tag before it. *)

val same_labels :
  name_label Place_map.t ->
  diagnostic list ->
  name_label Place_map.t ->
  diagnostic list ->
  bool
(** [same_labels names diagnostics names' diagnostics'] is whether the two say
    the same: the same words at each place, and the same diagnostics in any
    order. A label that says nothing is none. *)

val fail_with_answers :
  ?other_marks:Fixture.mark list ->
  Fixture.t ->
  name_label Place_map.t ->
  diagnostic list ->
  'a
(** [fail_with_answers ?other_marks fixture names diagnostics] prints [fixture]
    as it was written, and then with the marks of [names] and [diagnostics], and
    [other_marks] if it is given, in the place of its own, and raises [Failure].
    [other_marks] are those of a check that has words of its own, as the
    [refused: MESSAGE] of {!Rename_checks}. *)

val print_summaries : Fixture.t -> (string * place * string option) list -> unit
(** [print_summaries fixture summaries] prints what each tag stands for, from
    [summaries], which has a tag, a place of it, and its summary there, or
    [None] where it has none. A tag whose summaries are the same is printed as
    [TAG: SUMMARY], in the order of its first place, and a summary of several
    lines as it is. A tag whose summaries differ is printed with the lines of
    its places, and the summary of each under it as a mark, on one line:

    {v
    second, which differs:
    int g() { return t::second::size() + tt::second::size(); }
    //                  ^^^^^^ module t::second
    //                                       ^^^^^^ module tt::second
    v}

    The lines have the path of their file before them if [fixture] has more than
    one file. *)
