(** The name of a section of an `.editorconfig`, which says which files the
    section is for. {!Editorconfig} compiles each name once, as it reads the
    file, and matches it against a path for each file that it is asked about.

    The glob is in the syntax of the [dune-glob] library, which does the
    matching, and {b not} that of the EditorConfig spec. They agree on the
    common cases:

    {v
    glob              matches                      but not
    *.clm             a.clm   lib/a.clm            a.clmi   lib/a.clm/b
    lib/*.clm         lib/a.clm                    a.clm    lib/x/a.clm
    /lib/*.clm        lib/a.clm                    a.clm
    a?.clm            ab.clm                       abc.clm
    [ab].clm          a.clm   b.clm                c.clm
    [!ab].clm         c.clm                        a.clm
    {a,b}.clm         a.clm   x/b.clm              c.clm
    {a,lib/b}.clm     a.clm   lib/b.clm            x/a.clm
    \*.clm            *.clm                        a.clm
    v}

    A path is matched from the directory of the `.editorconfig`. A glob with no
    [/] in it is matched against the name of the file alone, so it is for a file
    at any depth, as `*.clm` is above. One with a [/] is matched against the
    whole path from that directory, and a [/] at its start makes no difference.

    Where [dune-glob] differs from the spec:

    {v
    glob              dune-glob                    the spec
    lib/**/*.clm      lib/x/a.clm only             also lib/a.clm, lib/x/y/a.clm
    **/a.clm          x/a.clm, not a.clm           both
    *                 not .bashrc                  .bashrc
    [a-c]             a, -, or c                   a, b, or c
    a/x[!a]y          also a/x/y                   not a/x/y
    {1..3}            only 1..3                    1, 2, or 3
    {a}               a                            {a}
    a\                a                            a\
    v}

    [**] crosses a [/] only at the start of a glob. Elsewhere it is one
    component that does not start with a dot. A glob that [dune-glob] rejects,
    such as one with a [\[] or a [{] that is not closed, or a [\]] or a [}] that
    is not opened, is for no file. *)

type t

val of_section_name : string -> t
(** [of_section_name name] is the glob that [name] is, as the text between the
    brackets of `[*.clm]`. Every text is a glob, also one that is for no file.
*)

val matches : t -> Path.t -> bool
(** [matches glob path] is whether [glob] is for the file [path], which is
    relative and from the directory of the `.editorconfig`. *)
