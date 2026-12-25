(** Core as C23, for a debug build: a failed check stops the program. *)

val emit : Core.t -> string
(** The C source of a module. *)

val entry_point : main:Symbol.t -> string
(** The C source of a `main` that calls the program's. *)

val runtime : Target.t -> string
(** The C source that every program needs once, whatever its modules. It does
    not compile where C's types are not those of the target. *)
