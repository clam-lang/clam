(** The lines that differ between two texts, as the parts of the first one to
    replace. The language server answers a request to format a file with them,
    so that the editor changes only those lines and keeps the cursor, the folds
    and the marks in the others.

    A line is what comes up to a newline and the newline itself, so the last
    line of a text that does not end with one is a line without it. Two lines
    are the same if they have the same bytes. From

    {v
    from              into
    0  int  x;        int x;
    7  int y;         int y;
    14 int  z;        int z;
    v}

    the hunks are the first and the last line, each with its formatted line, and
    the line in the middle is kept:

    {v
    0..7    "int x;\n"
    14..22  "int z;\n"
    v}

    {1 How it works}

    The lines that both texts start and end with are kept first, without a
    search. The lines between are compared with Myers' algorithm, which finds
    the fewest lines to remove and add, D, in a time of (N + M) * D for texts of
    N and M lines. If D is over [max_distance], the search stops, and all the
    lines between are one hunk. That keeps the time linear in the size of the
    texts when most lines change, as when a whole file is indented again. *)

type hunk = {
  replaced : Source.Span.t;
      (** The lines of [from] to replace. It covers nothing for lines that are
          only added: it is then the start of the line that they go before, or
          the end of [from]. *)
  replacement : string;  (** The lines of [into] that take their place. *)
}

val hunks : max_distance:int -> from:string -> into:string -> hunk list
(** [hunks ~max_distance ~from ~into] is what turns [from] into [into]: the
    lines of [from] that differ, each with what replaces them, in order. The
    spans do not overlap or touch, as lines that change next to each other are
    one hunk, and each is a place in [from] and not in the text that the hunks
    before it made.

    It is no hunk if the two texts are the same. If more than [max_distance]
    lines have to be removed or added, it is one hunk from the first line that
    differs to the last one. *)
