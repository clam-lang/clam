(** Core as C23, for a debug build: a failed check stops the program. *)

type emitted = { text : string; source_map : Source_map.t }

val emit : root:Path.t -> Core.t -> emitted
(** The C source of a module, which includes {!header}. [root] is what the
    directories of its C headers are relative to. *)

val compiler_flags : string list
(** The options that the C compiler must have for it. *)

type parameters =
  | No_parameters
  | Arguments
      (** What the program's `main` takes: nothing, or a slice of C's `argv`. *)

val entry_point : main:Symbol.t -> parameters -> string
(** A `main` that calls the program's, for the end of the root's source. *)

val header : string
(** `clam.h`, which has to be in the directory of the C that includes it. *)

val runtime : Target.t -> string
(** The C source that every program needs once, whatever its modules. It does
    not compile where C's types are not those of the target. *)
