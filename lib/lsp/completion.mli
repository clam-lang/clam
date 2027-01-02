(** Answers a completion request, which an editor sends as the user writes a
    name, with {!Semantic.Completion.at}.

    With the cursor after `shape::su`, where `shape` has a type `Point` and a
    function `sum`, the answer has both:

    {v
    label    kind       the edit
    Point    Struct     puts `Point` in the place of `su`
    sum      Function   puts `sum` in the place of `su`
    v}

    The editor shows those that fit `su`, and goes on with the same list while
    the user writes the rest of the word.

    After a `.` or a `->` the operator can change too. Say `p` is a `Person*?`,
    which can be null, and the cursor is after `p.ag`:

    {v
    label    filterText    the edit
    age      .age          puts `!.age` in the place of `.ag`
    v}

    The editor compares what is in the place of the edit, `.ag`, with the
    [filterText]. An edit can only be on the line of the cursor. So if the
    operator is on another line, the edit is for the word alone, and there is an
    additional one for the operator. *)

val at :
  Semantic.Workspace.t ->
  Document.t ->
  Linol.Lsp.Types.Position.t ->
  Linol.Lsp.Types.CompletionList.t
(** [at workspace doc position] is the names that can be written at [position]
    in the file of [doc]. It is complete, and it is empty where
    {!Semantic.Completion.at} is [None].

    Members have a [sortText], which keeps them in the order of their
    declaration. The protocol has no kind for a type, a functor or a module
    type. A type is a [Struct], a functor a [Module] as a module is, and a
    module type an [Interface]. *)
