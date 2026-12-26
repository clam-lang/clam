val constant : Target.t -> Interface.Elaborate.constant
(** The value of an expression that has one of the uses in
    [Interface.Elaborate.use], such as the length of an array. It reads no names
    but those it is given, so that the types of a module's interface can be
    known before its bodies are resolved. *)

val run :
  Target.t ->
  Modules.t ->
  resolved:Resolve.t ->
  interface:Interface.t ->
  Ast.file ->
  Typed.t * Source.Diagnostic.t list
(** Type check a module's [.clm]. [interface] has the types of its own names and
    of those of the modules it includes. The result has [Typed.Invalid] in it
    only where something was reported, by this phase or an earlier one. *)
