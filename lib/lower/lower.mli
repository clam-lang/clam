val realized : Interface.t -> Mono.realized
(** What {!Mono} is to put in the place of what a module type gives a module. *)

val run :
  interface:Interface.t -> file:Path.t -> text:string -> Typed.t -> Core.t
(** A checked module in Core. [file] and [text] are its source, which failed
    checks give positions in. The module must have no errors: this raises on
    [Typed.Invalid]. Operands are evaluated from left to right. *)
