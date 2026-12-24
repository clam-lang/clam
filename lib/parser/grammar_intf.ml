open Machinery

(** How much of a type's text could also be read as an expression. *)
type shape =
  | Type_only  (** [T*], [const T], [Vec<int>], [unsigned]: only a type *)
  | Name_like  (** a path, then [[e]] any number of times *)
  | Call_like
      (** a path with [(a, b)] somewhere after it: a function type, or a call *)

(** What [type_or_expr] read. *)
type operand =
  | Type_operand  (** a [Type] *)
  | Neutral_operand  (** a [TypeOrExpr] *)
  | Expr_operand

type variadic = Variadic_allowed | Variadic_unsupported
type level = File_level | Block_level
type attributes = Attributed | Bare
type named = Named | Unnamed
type declared = Declaration | Not_declaration

module type EXPR = sig
  val expr : state -> unit
  (** An assignment-expression, which is any expression, as there is no comma
      operator. *)

  val constant_expr : state -> unit
  (** A conditional-expression. *)

  val macro_invocation : state -> unit
  (** [#name], [#name "string"] or [#name(a, T)], at the macro name. *)
end

module type TYPES = sig
  val type_ : state -> shape
  (** A whole type. Reports an error and reads nothing when none starts here. *)

  val try_type : state -> stop:(Token.kind -> bool) -> shape option
  (** Attempt a type that must be followed by a [stop] token. [None] leaves the
      parser where it was. *)

  val type_or_expr : state -> stop:(Token.kind -> bool) -> operand
  (** The operand of [typeof], [alignas], [sizeof] and [alignof], and a macro
      argument: a [Type], an expression, or a [TypeOrExpr] where it could be
      both. *)

  val neutral : state -> unit
  (** A [TypeOrExpr], at a name that [try_type] read as [Name_like] or
      [Call_like]. *)

  val type_args : state -> unit
  (** [<T, auto>], at the [<]. *)

  val params : state -> variadic:variadic -> shape
  (** [(T a, U)], at the [(], into the node the caller has open. *)

  val alignas : state -> unit

  val declared_name : state -> ty:range -> named
  (** The name after a type whose tokens are [ty]. A C declarator around it is
      reported. *)
end

module type DECL = sig
  val declaration_only_first : Token.kind -> bool
  (** What starts a declaration and no expression or statement. *)

  val declaration_first : state -> bool
  (** What starts a declaration at file level. *)

  val declaration : state -> level:level -> unit

  val declaration_after_attributes :
    state -> mark -> attributes:attributes -> level:level -> unit

  val try_declaration : state -> mark -> declared
  (** At a name that starts a block item: a declaration if it can be one. *)

  val static_assert : state -> mark -> unit
end

module type STMT = sig
  val block : state -> unit
  (** A compound statement, at the [{]. *)
end
