(** Answers a request to format a file with {!Formatter}, as [clam-fmt] would
    with the editor's indentation.

    The options come first from the `.editorconfig` files of the file, and the
    editor's fill in what those leave out. The editor sends only the size of a
    tab and whether to indent with spaces, so the width is 80 columns unless
    [max_line_length] says otherwise:

    {v
    the editor                    .editorconfig        options
    tabSize 2, insertSpaces true  (none)               Spaces 2, Columns 80
    tabSize 2, insertSpaces false (none)               Tabs 2, Columns 80
    tabSize 2, insertSpaces true  indent_size = 4      Spaces 4, Columns 80
    tabSize 2, insertSpaces true  indent_style = tab   Tabs 2, Columns 80
    v} *)

val edits :
  Text_pos.encoding ->
  Linol.Lsp.Types.FormattingOptions.t ->
  Path.t ->
  string ->
  (Linol.Lsp.Types.TextEdit.t list, string) result
(** [edits encoding editor path text] is what turns [text], the file at [path]
    as the editor has it, into the formatted text, with the options that the
    editor sends in [editor]. It is an edit for each run of lines that changes,
    from {!Line_diff.hunks}, so that the editor keeps its cursor, folds and
    marks in the other lines. The edits are places in [text], counted in the
    characters of [encoding]. If more than 1000 lines are removed and added, all
    from the first line that changes to the last one is one edit.

    It is no edit for a text that is formatted already, or that is turned off
    with `// clam-fmt: off`. It is none for a text with a syntax error either,
    as its diagnostics show that already.

    It is an [Error] with the message and the line of each comment for
    [clam-fmt] that does nothing, as nothing else shows them. It is one too when
    an `.editorconfig` cannot be read, or when {!Formatter.Changed_program} says
    that the formatter has a bug. *)
