(** Writes text line by line, and remembers what each line was made from.

    {1 Example}

    `add.clm` is

    {v
    int add(int[] a, int i) {
        return a[i] + 1;
    }
    v}

    These are the lines of its C from the 11th on, each cut after its first
    words, and the part of `add.clm` that each was made from:

    {v
    11  int clam_add_34ec78fc_add(...)        add
    12  {                                     add
    13      unsigned long clam_2_tmp = ...    a[i]
    14      int clam_3_tmp = ...              a[i] + 1
    15      return clam_3_tmp;                return a[i] + 1;
    16  }                                     the } of the function
    v}

    The numbers and the parts are the {!source_map}. If clang warns about line
    14, the warning is shown at `a[i] + 1`.

    A line gets its part from the writer that writes it. All the writers made
    from one write to the same text:

    {v
    let w = Writer.within_part w span in          for a statement
    Writer.line w "{";
    Writer.line (Writer.indented w) "return 0;";  the same part, further in
    Writer.line w "}"
    v}

    {1 For a debugger}

    A debugger has only the line numbers that the C compiler gives it. `#line 2`
    says that the next line of C is line 2 of the source, and the C compiler
    counts on from there by itself. So a directive is written only where that
    count would be wrong, and has the file only where that changes:

    {v
    #line 1 "add.clm"
    int clam_add_34ec78fc_add(...)            is line 1, so the next would be 2
    #line 1
    {                                         is line 1, so the next would be 2
        unsigned long clam_2_tmp = ...        is line 2, as it should be
    #line 2
        int clam_3_tmp = ...
    v} *)

type t
(** Where to write, how far in, and the part of the source that it is for. *)

val create : Source.Lines.t Path.Map.t option -> t
(** [create source_lines] is a writer of a new text, for no part of the source.
    With [source_lines], which has the lines of each file that the text is made
    from, it writes the `#line` directives. *)

val within : t -> Source_map.place -> t
(** [within w place] writes to the same text what is made from [place] in the
    source. *)

val within_part : t -> Source.Span.t -> t
(** [within_part w span] writes to the same text what is made from [span] of the
    file that [w] is for. It raises if [w] is for no part of the source. *)

val indented : t -> t
(** [indented w] writes to the same text, four spaces further in. *)

val line : t -> ('a, Format.formatter, unit, unit) format4 -> 'a
(** [line w format ...] writes one whole line, without the newline at its end in
    [format]. It raises if the text has a newline in it, as the lines after it
    would then have wrong numbers. *)

val header_lines : t -> string list -> unit
(** [header_lines w lines] writes whole lines as {!line} does, but the C
    compiler takes them for lines of a system header, and has no warnings about
    them. It is for what a header of the program says. For line 7 of `main.clm`:

    {v
    CLAM_LINE_MARKERS_BEGIN
    # 7 "main.clm" 3
    unsigned int clam_0_tmp = (MASK);
    # 7 "main.clm"
    CLAM_LINE_MARKERS_END
    v}

    The two names are macros of `clam.h`, which allow the lines with `#`. They
    are an extension of C. *)

val text : t -> string
(** [text w] is everything written so far, by [w] and by the others that write
    to the same text. *)

val source_map : t -> Source_map.t
(** [source_map w] has every line that was written for a part of the source. *)
