val length : Target.t -> Ast.expr -> (Z.t, Source.Diagnostic.t list) result
(** The value of an expression that is the length of an array, or what is wrong
    with it. It reads no names, so that the types of a module's interface can be
    known before its bodies are resolved. *)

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
