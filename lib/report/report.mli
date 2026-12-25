val render :
  color:bool -> file:Path.t -> src:string -> Source.Diagnostic.t -> string
(** A diagnostic drawn over the lines of its source, with its label, notes and
    related spans. A related span that touches the primary one is given as a
    note. *)
