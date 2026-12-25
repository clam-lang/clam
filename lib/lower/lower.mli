val run :
  interface:Interface.t -> file:Path.t -> text:string -> Typed.t -> Core.t
(** A checked module in Core. [file] and [text] are its source, which failed
    checks give positions in. The module must have no errors: this raises on
    [Typed.Invalid]. Operands are evaluated from left to right. *)
