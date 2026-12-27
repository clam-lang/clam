(** Core as C23, for a debug build: a failed check stops the program. *)

type parameters =
  | No_parameters
  | Arguments
      (** What the program's `main` takes: nothing, or a slice of C's `argv`. *)

type entry_point = { main : Symbol.t; parameters : parameters }
(** The program's `main`, which C's calls. *)

type emitted = { text : string; source_map : Source_map.t }

val emit :
  ?module_lines:Source.Lines.t ->
  ?entry_point:entry_point ->
  root:Path.t ->
  Core.t ->
  emitted
(** The C source of a module, which includes {!header}. [root] is what the
    directories of its C headers are relative to. With the [module_lines] of the
    module, a debugger shows it and not the C. With an [entry_point], C's `main`
    is at the end. *)

val compiler_flags : string list
(** The options that the C compiler must have for it. *)

val header : string
(** `clam.h`, which has to be in the directory of the C that includes it. *)

val runtime : Target.t -> string
(** The C source that every program needs once, whatever its modules. It does
    not compile where C's types are not those of the target. *)
