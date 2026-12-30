(** For unit tests: the phases up to [Check], over a module that includes
    nothing. Every diagnostic is printed. *)

type checked = { interface : Interface.t; typed : Typed.t }

val check : string -> checked
(** A module named [main], from its source. *)

val symbols : Typed.t -> Symbol.Supply.t
(** [symbols typed] is new symbols of the module [typed], for [Lower.run]. *)
