(** Written types as types. It keeps what elaborating the types of one file
    accumulates: the structs and enums whose bodies it has seen and the
    diagnostics.

    The members of a struct wait until [finish], so that a name can be bound to
    a struct whose members use that name. *)

type t

(** What a constant expression is for. *)
type use =
  | Length
  | Enumerator
  | Width  (** of a bit-field *)
  | Assertion of { message : Token.t option }  (** which must not be zero *)

type constant_value = { ty : Integer.t; value : Z.t }

type evaluated = {
  found : constant_value option;  (** [None] when what is wrong was reported *)
  diagnostics : Source.Diagnostic.t list;
}

type constant =
  use -> names:constant_value String.Map.t -> Ast.expr -> evaluated
(** The value of a constant expression, and what there is to report about it.
    [names] are the enumerators it can have in it. *)

type declared = { token : Token.t; enum : Ty.enum; value : Z.t }
(** An enumerator, which is a constant where the body of its enum is. *)

val create :
  Target.t ->
  Symbol.Module_id.t ->
  Symbol.Body_id.origin ->
  structs:Ty.structs ->
  enums:Ty.enums ->
  constant:constant ->
  name:(t -> Ast.path -> Ty.slot) ->
  tag:(t -> Ast.ty_tag -> Ast.path -> Ty.slot) ->
  t
(** [structs] and [enums] are the ones known already. [name] gives the type that
    a path names, and reports one that names no type. [tag] does the same for
    the path of a [struct m::name]. *)

val result : t -> Ast.type_ -> Ty.t
(** The type of what a function returns, which can be `void`. *)

val param : t -> Ast.param -> Ty.t
(** The type of a parameter, which can be an abstract type, as the result can.
*)

val operand : t -> Ast.type_ -> Ty.slot
(** The type of a compound literal or of a conversion, which must have a size.
*)

val inferred_qualifiers : t -> Ast.var_decl -> Ty.qualifiers
(** Those of a variable whose type is inferred: `const auto x = 1;`. *)

val param_qualifiers :
  named:(Ast.path -> Ty.qualifiers) -> Ast.type_ -> Ty.qualifiers
(** Whether a parameter is `const` in the body of the function, which its type
    is not. [named] gives the qualifiers of a type by its name. *)

val variable : t -> Ast.type_ -> initializer_:Ast.expr option -> Ty.slot
(** The type of each variable that a type is written for, by its initializer,
    which gives `T[*]` its length. The type is elaborated once, before the first
    of them. *)

val either : t -> Ast.type_or_expr -> Ty.slot
(** The type of a value, where the parser cannot tell it from an expression. *)

val definition : t -> name:string -> Ast.type_ -> Ty.slot
(** The type that a `type` gives a name. *)

val definition_of_abstract : t -> name:string -> Ast.type_ -> Ty.slot
(** The same, for a name that the interface declares abstract. It must not be
    `void`, as functions can take it by value. *)

val static_assert : t -> Ast.static_assert -> unit
(** Report an assertion that does not hold. *)

val incomplete : t -> Ty.t -> (Source.Span.t -> Source.Diagnostic.t) option
(** What is said where a type with no size needs one: an abstract type, or one
    of C's whose body is not known. [None] if it has a size. *)

val finish : t -> declared list
(** Elaborate the members of every struct seen since the last time, and give the
    enumerators seen since then. *)

val structs : t -> Ty.structs
val enums : t -> Ty.enums
val report : t -> Source.Diagnostic.t -> unit
val diagnostics : t -> Source.Diagnostic.t list

val collecting : t -> (unit -> 'a) -> 'a * Source.Diagnostic.t list
(** What a function gives, and what it reports, which is only given here. *)
