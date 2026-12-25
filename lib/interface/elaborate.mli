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
  length:(Ast.expr -> (Z.t, Source.Diagnostic.t list) result) ->
  name:(t -> Ast.path -> Ty.slot) ->
  t
(** [structs] are the ones known already. [name] gives the type that a path
    names, and reports one that names no type. [length] is the value of a
    constant expression, or what is wrong with it. *)

val result : t -> Ast.type_ -> Ty.t
(** The type of what a function returns, which can be `void`. *)

val param : t -> Ast.type_ -> Ty.slot
(** The type of a parameter, which can be an abstract type, as the result can.
*)

val value : t -> Ast.type_ -> Ty.slot
(** The type of a member or an operand, which must have a size. *)

val param_constness : t -> Ast.type_ -> Ty.constness
(** Whether a parameter is `const` in the body of the function, which its type
    is not. For a type that [param] has given and has no error. *)

val variable : t -> Ast.type_ -> initializer_:Ast.expr option -> Ty.slot
(** The type of each variable that a type is written for, by its initializer,
    which gives `T[*]` its length. The type is elaborated once, before the first
    of them. *)

val either : t -> Ast.type_or_expr -> Ty.slot
(** The type of a value, where the parser cannot tell it from an expression. *)

val value_named : t -> Ast.path -> Ty.slot
(** The same, for a type that is only a name. *)

val definition : t -> name:string -> Ast.type_ -> Ty.slot
(** The type that a `type` gives a name. *)

val definition_of_abstract : t -> name:string -> Ast.type_ -> Ty.slot
(** The same, for a name that the interface declares abstract. It must not be
    `void`, as functions can take it by value. *)

val incomplete : Symbol.t -> Source.Span.t -> Source.Diagnostic.t
(** What is said where an abstract type needs a size. *)

val finish : t -> unit
(** Elaborate the members of every struct seen since the last time. *)

val structs : t -> Ty.structs
val report : t -> Source.Diagnostic.t -> unit
val diagnostics : t -> Source.Diagnostic.t list
