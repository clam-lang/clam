(** A text that can be laid out in several ways, and the choice between them by
    the width of a line. [Layout] makes one of a Clam program, and [Formatter]
    prints it.

    This is Wadler's "A prettier printer" in the strict form of Lindig's
    "Strictly Pretty".

    {1 An example}

    A call is a {!group} with a {!softline} inside each parenthesis and a
    {!line} after each comma:

    {[
    group
      (concat
         [
           text "f(";
           nest (concat [ softline; text "first,"; line; text "second" ]);
           softline;
           text ")";
         ])
    ]}

    A group has one rule: it is on one line if it fits there, and otherwise
    {e all} of its own lines are newlines. With a width of 20 and of 10:

    {v
    f(first, second)        f(
                                first,
                                second
                            )
    v}

    A group inside a broken one is decided on its own, so the outer ones break
    first. There is no way to fill a line with as many items as fit, since one
    longer item would then move all those after it. *)

type t

val empty : t

val text : string -> t
(** [text s] is [s] as it is. It can have newlines in it, as a block comment
    does. What is after a newline is not indented. *)

val space : t
(** A space. It is left out at the end of a line, and two of them are one. *)

val line : t
(** A space, or a newline if the group around it is broken. *)

val softline : t
(** Nothing, or a newline if the group around it is broken. *)

val hardline : t
(** Always a newline, which breaks every group around it. Two of them with
    nothing in between are one. *)

val or_blank_line : t -> t
(** [or_blank_line line] is [line] with an empty line after it, if it becomes a
    newline. [line] is one of {!line}, {!softline} and {!hardline}. *)

val line_comment : string -> t
(** [line_comment s] is [s], after which nothing can be on the same line. What
    comes next starts a new line, and that breaks the groups that have both in
    them. The comment itself never makes a group too long:

    {v
    if (done) return; // the group ends before the comment, and is not broken
    v} *)

val concat : t list -> t

val nest : t -> t
(** [nest doc] is [doc] with the newlines in it indented by 4 more columns. *)

val group : t -> t
(** [group doc] is [doc] on one line if that fits and has no newline in it, and
    otherwise with all its own lines broken. What follows the group on the same
    line, such as a [;], has to fit too. *)

val render : width:int -> t -> string
(** [render ~width doc] is the text of [doc], in lines of at most [width] bytes
    where the groups allow it. It ends in a newline, unless it is empty. *)
