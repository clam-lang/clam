(** Draws diagnostics for a terminal, over the lines of source that they are
    about. [Source.Diagnostic] says what is in one.

    {v
    int main() {
        int total = 1;
        int total = 2;
        return total;
    }
    v}

    gives this, where the frame is printed with box-drawing characters:

    {v
    error: the name `total` is declared multiple times
        +- main.clm:3:9
      2 |      int total = 1;
        |          ----- previous declaration of `total` here
      3 |      int total = 2;
        |          ^^^^^ `total` redeclared here
    v}

    A diagnostic about the file as a whole has no source to draw:

    {v
    error: `main` function not found
        = in main.clm
    v} *)

type file
(** A source file that diagnostics are drawn over. *)

val file : name:Path.t -> string -> file
(** [file ~name text] is the file with this [text], and [name] is what it is
    called in what is printed. Its lines are found once, so make one for all the
    diagnostics of a file. *)

val render : file -> Source.Diagnostic.t -> string
(** [render file diagnostic] is the text to print, without colours and without a
    newline at its end. [diagnostic] has to be about [file].

    A related span that touches the span of [diagnostic] cannot be drawn beside
    it. What it says is given as a note instead. *)
