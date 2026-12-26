type file
(** A source file that diagnostics are drawn over. *)

val file : name:Path.t -> string -> file
(** From its text. Its lines are found once, so make one for all the diagnostics
    of a file. *)

val render : color:bool -> file -> Source.Diagnostic.t -> string
(** A diagnostic drawn over the lines of its source, with its label, notes and
    related spans. A related span that touches the primary one is given as a
    note. *)
