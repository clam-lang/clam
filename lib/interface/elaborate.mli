(** Written types as types. It keeps what elaborating the types of one file
    accumulates: the structs and enums whose bodies it has seen.

    The members of a struct wait until [finish], so that a name can be bound to
    a struct whose members use that name. *)

type t

(** What a constant expression in a type is for. *)
type use =
  | Length
  | Index  (** of a designator, where it gives an array its length *)
  | Enumerator
  | Width  (** of a bit-field *)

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
  diagnostics:Source.Diagnostics.t ->
  structs:Ty.structs ->
  enums:Ty.enums ->
  constant:constant ->
  name:(t -> Ast.path -> Ty.slot) ->
  tag:(t -> Ast.ty_tag -> Ast.path -> Ty.slot) ->
  declare:(declared -> unit) ->
  t
(** What is wrong is reported to [diagnostics]. [structs] and [enums] are the
    ones known already. [name] gives the type that a path names, and reports one
    that names no type. [tag] does the same for the path of a [struct m::name].
    [declare] is given each enumerator when its enum is read. *)

val in_module_type :
  t ->
  name:(t -> Ast.path -> Ty.slot) ->
  tag:(t -> Ast.ty_tag -> Ast.path -> Ty.slot) ->
  declare:(declared -> unit) ->
  t
(** For the types in a module type of the same file, which see other names. What
    either has seen of the bodies in the file, the other knows. *)

val result : t -> Ast.type_ -> Ty.t
(** The type of what a function returns, which can be `void`. *)

val param : t -> Ast.param -> Ty.t
(** The type of a parameter, which can be an abstract type, as the result can.
*)

val operand : t -> Ast.type_ -> Ty.slot
(** The type of a compound literal or of a conversion, which must have a size.
*)

val inferred : t -> Ast.var_decl -> from:Ast.expr -> Ty.t -> Ty.slot
(** What a variable holds whose type is that of its initializer, with the
    qualifiers beside `auto`: `const auto x = 1;`. *)

val param_qualifiers :
  named:(Ast.path -> Ty.qualifiers) -> Ast.type_ -> Ty.qualifiers
(** Whether a parameter is `const` in the body of the function, which its type
    is not. [named] gives the qualifiers of a type by its name. *)

val variables :
  t -> Ast.type_ -> Ast.variable list -> (Ast.variable * Ty.slot) list
(** The type of each variable that a type is written for. Its initializer gives
    `T[*]` its length. The type is elaborated once. *)

val either : t -> Ast.type_or_expr -> Ty.slot
(** The type of a value, where the parser cannot tell it from an expression. *)

val definition : t -> name:string -> Ast.type_ -> Ty.slot
(** The type that a `type` gives a name. *)

val definition_of_abstract : t -> name:string -> Ast.type_ -> Ty.slot
(** The same, for a name that the interface declares abstract. It must not be
    `void`, as functions can take it by value. *)

val incomplete : t -> Ty.t -> (Source.Span.t -> Source.Diagnostic.t) option
(** What is said where a type with no size needs one: an abstract type, or one
    of C's whose body is not known. [None] if it has a size. *)

val instantiate :
  t ->
  Symbol.Body_id.t ->
  of_:Symbol.Body_id.t ->
  used_at:Source.Span.t ->
  Ty.substitution ->
  unit
(** [instantiate t id ~of_ ~used_at substitution] makes the struct, union, enum
    or enum union [id] an instance of [of_]: it has the same members, with the
    substitution applied to the type of each. For [Ord<Key = int>] it turns
    [Key*] into [int*]. What is wrong with a member then, such as a type that is
    too large, is reported at [used_at]. The substitution is not used before
    [finish]. *)

val finish : t -> unit
(** Elaborate the members of every struct seen since the last time. *)

val structs : t -> Ty.structs
val enums : t -> Ty.enums
