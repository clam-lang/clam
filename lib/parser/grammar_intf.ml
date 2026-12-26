open Machinery

(** What [type_or_expr] read. *)
type operand =
  | Type_operand  (** a [Type] *)
  | Neutral_operand  (** a [TypeOrExpr] *)
  | Expr_operand

type variadic = Variadic_allowed | Variadic_unsupported
type level = File_level | Block_level
type attributes = Attributed | Bare
type named = Named | Unnamed

(** What a declared name declares. All but the name of a type definition come
    after a type, whose tokens are the range. *)
type declaring =
  | Variable of range
  | Parameter of range
  | Member of range
  | Type_name

(** What starts the parentheses of [if] and [switch]. *)
type header =
  | Header_declaration_then_condition  (** [int n = f(); n > 0] *)
  | Header_declaration_alone
      (** [T*? p = g()]: the variable is the condition *)
  | Header_no_declaration

(** What an expression statement or an item of a [for] held. *)
type expressed = Assignment_read | Expression_read

module type EXPR = sig
  val expr : state -> unit
  (** Any expression. There is no comma operator, and an assignment is a
      statement, so one here is reported. *)

  val expression_or_assignment : state -> expressed
  (** What an expression statement holds: an expression, or a target, an
      assignment operator and a value, read into the node the caller has open.
  *)

  val item : state -> expressed
  (** The same, as one of the list in the first or last clause of a [for]: a
      comma after it is the caller's. *)

  val expression : state -> unit
  (** C23's expression: where a comma would be the comma operator and not a
      separator. *)

  val constant_expr : state -> unit
  (** A conditional-expression. *)

  val parenthesised_operand : state -> unit
  (** The operand of [typeof] and [alignas]: a type or an expression in
      parentheses. *)

  val macro_invocation : state -> unit
  (** [#name], [#name "string"] or [#name(a, T)], at the macro name. *)
end

(** What was read as the type of a declaration. *)
type type_kind =
  | Rejected_tag
      (** it has a tag where only C allows one, which was reported, so no name
          is expected after it *)
  | Function_type  (** it ends with the parameters of a function *)
  | Other_type

module type TYPES = sig
  val type_ : state -> unit
  (** A whole type. Reports an error and reads nothing when none starts here. *)

  val type_kind : state -> type_kind
  (** [type_], and what kind of type it was. *)

  val type_in_definition : state -> unit
  (** The same, for what a [type] names. A qualifier of the type itself, as in
      [const int] or [int* const], is an error. *)

  val qualifiers : state -> Token.t option
  (** Any number of qualifiers. Gives the first of them. *)

  val type_or_expr : state -> stop:(Token.kind -> bool) -> operand
  (** The operand of [typeof], [alignas], [sizeof] and [alignof], and a macro
      argument: a [Type], an expression, or a [TypeOrExpr] where it could be
      both. *)

  val neutral : state -> unit
  (** A [TypeOrExpr], at a name where [Lookahead.type_] finds a type that is
      [Name_like] or [Call_like]. *)

  val type_args : state -> unit
  (** [<T, auto>], at the [<]. *)

  val params : state -> variadic:variadic -> unit
  (** [(T a, U)], at the [(], into the node the caller has open. *)

  val alignas : state -> unit

  val declared_name : state -> declaring -> named
  (** The name that is declared. A C declarator around it is reported. *)
end

module type DECL = sig
  val declaration_only_first : Token.kind -> bool
  (** What starts a declaration and no expression or statement. *)

  val declaration_first : state -> bool
  (** What starts a declaration at file level. *)

  val declaration : state -> level:level -> unit

  val declaration_after_attributes :
    state -> mark -> attributes:attributes -> level:level -> unit

  val declares : state -> bool
  (** Whether a declaration begins here, where an expression or an assignment
      could be too: the first clause of a [for]. *)

  val header_declaration : state -> header
  (** After the [(] of [if], [switch] or [while]: a declaration if one begins
      here, up to its [;], or up to the [)] when it is the condition. *)

  val declaration_list : state -> unit
  (** Declarations up to a [}] or the end of the file: the contents of a file, a
      module body or a module type. *)

  val static_assert : state -> mark -> unit

  val header_name : state -> unit
  (** At the [<] after a macro invocation: C's [#include <stdio.h>], reported
      and skipped to the end of its line or a [;]. *)
end

module type MODULES = sig
  val module_declaration : state -> mark -> level:level -> unit
  (** A module, a functor or a module type, at [module], into the declaration's
      node. *)

  val using_declaration : state -> mark -> level:level -> unit
  (** At [using], into the declaration's node. *)
end

module type STMT = sig
  val block : state -> unit
  (** A compound statement, at the [{]. *)

  val unbraced_block : state -> unit
  (** The items of a block whose [{] is missing, through its [}]. *)

  val statement_only_first : Token.kind -> bool
  (** A keyword that starts a statement and no declaration. *)

  val lost_statements : state -> margin:int -> unit
  (** Statements where a declaration should be, taken to be the rest of a
      function that lost its header or its [{]: block items for as long as they
      are indented past the column [margin], then the [}] after them. *)
end
