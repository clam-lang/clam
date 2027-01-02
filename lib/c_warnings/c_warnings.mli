(** Shows what clang finds suspicious in the C of a module as warnings about the
    source that it is made from.

    Clang knows much that we don't check, such as whether a format string of
    `printf` fits its arguments. It says so about lines of the C, which the user
    never sees. This library finds the place in the `.clm` that such a line was
    made from.

    {1 A walkthrough}

    This is `defer.clm`, whose second line does nothing:

    {v
    1  int shrink(int n) {
    2      defer n = n;
    3      if (n > 3) {
    4          return 1;
    5      }
    6      return 0;
    7  }
    v}

    What is deferred runs at each `return`, so the C has the assignment twice:

    {v
    12      if (clam_2_tmp)
    13      {
    14          clam_0_n = clam_0_n;     <-- [-Wself-assign]
    15          return 1;
    16      }
    17      clam_0_n = clam_0_n;         <-- [-Wself-assign]
    18      return 0;
    v}

    - Clang reads this C and gives two warnings, for the lines 14 and 17.
    - The {!Source_map.t}, which was made with the C, says that both lines come
      from `n = n` on line 2 of `defer.clm`.
    - Both have the same place and the same kind, so they become one warning.
    - It gets a text of our own. That of clang is about `clam_0_n`, which means
      nothing to the user.

    {v
      line 14 --- source map ---+
                                +---> n = n, Self_assignment ---> one warning
      line 17 --- source map ---+
    v}

    {v
    warning: assignment of a variable to itself
        +-- defer.clm:2:11
      2 |      defer n = n;
        |            ^^^^^^ has no effect
    v}

    Clang's own text is only kept where it says more, as a note. That of a
    format has the types, or says which part of the format is wrong. That of a
    deprecated name has what the header says to use instead.

    {v
    warning: suspicious format string
      = note: clang says: format specifies type 'char *' but the argument has
              type 'int'
    v} *)

(** What to do with a warning whose flag this library does not know, as a new
    clang can have one. *)
type without_text =
  | Is_shown
      (** as a warning at its place in the source, with what clang says:

          {v
          warning: clang warns about the C that this is compiled to
            = note: clang says: unused variable 'n'
            = note: clam has no text of its own for `-Wunused-variable` yet:
                    please report this
          v}

          The program may be fine, so it is still built. *)
  | Raises
      (** For `-fverify-intermediate-code`, which looks for mistakes in the
          compiler, and which all of our tests have. *)

type result = {
  diagnostics : Source.Diagnostic.t list Path.Map.t;
      (** the warnings about each file that the C was generated from, sorted by
          position *)
  lines_with_noescape : int list;
      (** each line of the C that uses a function as one of a type that has a
          `noescape`, and is right apart from that. Clang has an error for it,
          which {!C_backend.allow_noescape} turns off. *)
}

val in_c :
  C_headers.configuration ->
  root:Path.t ->
  header:string ->
  without_text:without_text ->
  Source_map.t ->
  core:Core.t ->
  string ->
  result
(** [in_c configuration ~root ~header ~without_text source_map ~core c] is what
    clang finds in [c]. [source_map] is the one that came with [c], and [core]
    is what [c] was made from.

    [header] is the text of `clam.h`, which [c] includes. No file with that name
    is read. [root] is the directory that the C headers which [c] includes are
    looked up from, and [configuration] says where else to look.

    If [c] is nested deeper than clang reads, as for a chain of 2500 `? :`, the
    only diagnostic is an error, at the place where it gets too deep:

    {v
    error: code is nested too deeply
      = note: clang says: bracket nesting level exceeded maximum of 2048
      = help: move a part of it into a function of its own
    v}

    This raises if clang finds any other error in [c], if what it finds is at a
    line that comes from no part of the source, or if [c] uses a pointer to a
    function as one of another type, where they differ in more than `noescape`.
    Each is a mistake in the compiler.

    [without_text] says what a warning with an unknown flag does. *)
