val run : interface:Interface.t -> Typed.t -> Core.t
(** A checked module in Core. The module must have no errors: this raises on
    [Typed.Invalid]. Operands are evaluated from left to right. *)
