val run :
  Target.t ->
  Modules.t ->
  resolved:Resolve.t ->
  interface:Interface.t ->
  Ast.file ->
  Typed.t * Source.Diagnostic.t list
(** Type check a module's [.c6]. [interface] has the types of its own names and
    of those of the modules it includes. The result has [Typed.Invalid] in it
    only where something was reported, by this phase or an earlier one. *)
