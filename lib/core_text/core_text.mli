(** Core as text, for tests and for errors in the compiler itself. It is written
    like Clam where Clam has the same thing. A local that is not in the source
    is a number, as [%4]. What Clam has no syntax for is written like a macro,
    as [#check_index(i, 3)]. [editors/tree-sitter-clam-core] is its grammar. *)

val pp_ty : Format.formatter -> Core.ty -> unit
val pp_slot : Format.formatter -> Core.slot -> unit
val pp_place : Format.formatter -> Core.place -> unit
val pp_static : Format.formatter -> Core.static -> unit
val pp_operand : Format.formatter -> Core.operand -> unit
val pp_rvalue : Format.formatter -> Core.rvalue -> unit
val pp_stmt : Format.formatter -> Core.stmt -> unit

val pp : Format.formatter -> Core.t -> unit
(** The whole module. A name has a number after it only if something else has it
    too, as [x%1]. The other functions here can't tell, so they number every
    one. *)
