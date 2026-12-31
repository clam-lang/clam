(** The name of a section of an `.editorconfig`, which says which files the
    section is for. {!Editorconfig} compiles each name once, as it reads the
    file, and matches it against a path for each file that it is asked about.

    {v
    glob              matches                      but not
    *.clm             a.clm   lib/a.clm            a.clmi   lib/a.clm/b
    lib/*.clm         lib/a.clm                    a.clm    lib/x/a.clm
    /lib/*.clm        lib/a.clm                    a.clm
    lib/**/*.clm      lib/a.clm   lib/x/y/a.clm    a.clm
    a?.clm            ab.clm                       abc.clm
    [ab].clm          a.clm   b.clm                c.clm
    [!ab].clm         c.clm                        a.clm
    [a-c].clm         b.clm                        d.clm
    {a,b}.clm         a.clm   x/b.clm              c.clm
    {a,lib/b}.clm     a.clm   lib/b.clm            x/a.clm
    t{1..12}.clm      t1.clm   t12.clm   t01.clm   t0.clm   t13.clm
    t{-2..2}.clm      t-2.clm   t0.clm             t-3.clm
    \*.clm            *.clm                        a.clm
    v}

    A path is matched from the directory of the `.editorconfig`. A glob with no
    [/] in it is for a file at any depth below that, as `*.clm` is above. One
    with a [/] is for paths from that directory, and a [/] at its start makes no
    difference. [**/] is any number of directories, also none.

    A [\[] with no [\]] after it, a [{] with no [}], and a range whose low end
    is above its high end stand for themselves. So does a brace with one
    choice and no range in it: `{a}` matches only `{a}`. *)

type t

val of_section_name : string -> t
(** [of_section_name name] is the glob that [name] is, as the text between the
    brackets of `[*.clm]`. Every text is a glob. *)

val matches : t -> Path.t -> bool
(** [matches glob path] is whether [glob] is for the file [path], which is
    relative and from the directory of the `.editorconfig`. *)
