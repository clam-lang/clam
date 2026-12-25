(** Written types as types. It keeps what elaborating the types of one file
    accumulates: the structs whose bodies it has seen and the diagnostics.

    The members of a struct wait until [finish], so that a name can be bound to
    a struct whose members use that name. *)

type t

val create :
  Target.t ->
  Symbol.Module_id.t ->
  Symbol.Struct_id.origin ->
  structs:Ty.structs ->
  name:(t -> Ast.path -> Ty.t) ->
  t
(** [structs] are the ones known already. [name] gives the type that a path
    names, and reports one that names no type. *)

val result : t -> Ast.type_ -> Ty.t
(** The type a function returns, which can be `void`. *)

val value : t -> Ast.type_ -> Ty.t
(** The type of a variable, a parameter or a member. *)

val value_named : t -> Ast.path -> Ty.t
(** The same, for a type that is only a name. *)

val definition : t -> name:string -> Ast.type_ -> Ty.t
(** The type that a `type` gives a name. *)

val finish : t -> unit
(** Elaborate the members of every struct seen since the last time. *)

val structs : t -> Ty.structs
val report : t -> Source.Diagnostic.t -> unit
val diagnostics : t -> Source.Diagnostic.t list
