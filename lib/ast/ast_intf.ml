module Types = struct
  type 'k node = 'k View.t
  type file = [ `File ] node
  type error = [ `Error ] node
  type type_def = [ `Type_def ] node
  type var_decl = [ `Var_decl ] node
  type variable = [ `Variable ] node
  type fn_decl = [ `Fn_decl ] node
  type type_param = [ `Type_param ] node
  type param = [ `Param ] node
  type static_assert = [ `Static_assert ] node
  type macro_decl = [ `Macro_decl ] node
  type attr_decl = [ `Attr_decl ] node
  type module_decl = [ `Module_decl ] node
  type module_type_decl = [ `Module_type_decl ] node
  type using_decl = [ `Using_decl ] node
  type module_body = [ `Module_body ] node
  type functor_param = [ `Functor_param ] node
  type module_ascription = [ `Module_ascription ] node
  type mt_path = [ `Mt_path ] node
  type mt_with = [ `Mt_with ] node
  type mt_body = [ `Mt_body ] node
  type type_binding = [ `Type_binding ] node
  type me_path = [ `Me_path ] node
  type me_apply = [ `Me_apply ] node
  type me_switch = [ `Me_switch ] node
  type module_case = [ `Module_case ] node
  type attr_spec = [ `Attr_spec ] node
  type attr = [ `Attr ] node
  type alignas = [ `Alignas ] node
  type type_ = [ `Type ] node
  type ty_basic = [ `Ty_basic ] node
  type ty_name = [ `Ty_name ] node
  type path = [ `Path ] node
  type ty_struct = [ `Ty_struct ] node
  type ty_enum = [ `Ty_enum ] node
  type ty_enum_union = [ `Ty_enum_union ] node
  type ty_tag = [ `Ty_tag ] node
  type ty_typeof = [ `Ty_typeof ] node
  type member = [ `Member ] node
  type member_declarator = [ `Member_declarator ] node
  type enumerator = [ `Enumerator ] node
  type pointer_suffix = [ `Pointer_suffix ] node
  type optional_suffix = [ `Optional_suffix ] node
  type array_suffix = [ `Array_suffix ] node
  type fn_suffix = [ `Fn_suffix ] node
  type type_or_expr = [ `Type_or_expr ] node
  type neutral_index = [ `Neutral_index ] node
  type neutral_args = [ `Neutral_args ] node
  type block = [ `Block ] node
  type return_stmt = [ `Return_stmt ] node
  type expr_stmt = [ `Expr_stmt ] node
  type assign_stmt = [ `Assign_stmt ] node
  type empty_stmt = [ `Empty_stmt ] node
  type if_stmt = [ `If_stmt ] node
  type cond_header = [ `Cond_header ] node
  type switch_stmt = [ `Switch_stmt ] node
  type case_clause = [ `Case_clause ] node
  type case_label = [ `Case_label ] node
  type case_pattern = [ `Case_pattern ] node
  type while_stmt = [ `While_stmt ] node
  type do_stmt = [ `Do_stmt ] node
  type for_stmt = [ `For_stmt ] node
  type loop_stmt = [ `Loop_stmt ] node
  type break_stmt = [ `Break_stmt ] node
  type continue_stmt = [ `Continue_stmt ] node
  type defer_stmt = [ `Defer_stmt ] node
  type labeled_stmt = [ `Labeled_stmt ] node
  type expr_lit = [ `Expr_lit ] node
  type expr_path = [ `Expr_path ] node
  type expr_paren = [ `Expr_paren ] node
  type expr_prefix = [ `Expr_prefix ] node
  type expr_postfix = [ `Expr_postfix ] node
  type expr_binary = [ `Expr_binary ] node
  type expr_cond = [ `Expr_cond ] node
  type expr_call = [ `Expr_call ] node
  type expr_index = [ `Expr_index ] node
  type expr_member = [ `Expr_member ] node
  type expr_slice = [ `Expr_slice ] node
  type expr_sizeof = [ `Expr_sizeof ] node
  type expr_alignof = [ `Expr_alignof ] node
  type expr_compound = [ `Expr_compound ] node
  type expr_cast = [ `Expr_cast ] node
  type expr_macro = [ `Expr_macro ] node
  type expr_braced = [ `Expr_braced ] node
  type init_item = [ `Init_item ] node
  type designator = [ `Designator ] node

  type decl =
    | Decl_type of type_def
    | Decl_var of var_decl
    | Decl_fn of fn_decl
        (** a declaration, or a definition when it has a body *)
    | Decl_static_assert of static_assert
    | Decl_macro of macro_decl
        (** [#name(args);] where a declaration is expected *)
    | Decl_attr of attr_decl
    | Decl_module of module_decl  (** a module or a functor *)
    | Decl_module_type of module_type_decl
    | Decl_using of using_decl
    | Decl_error of error

  type module_type =
    | Mt_path of mt_path  (** [m::S] *)
    | Mt_with of mt_with  (** [S<N = T>] *)
    | Mt_body of mt_body  (** [{ ... }], written in place *)
    | Mt_error of error

  type module_expr =
    | Me_path of me_path  (** [a::b] *)
    | Me_macro of expr_macro  (** [#include "name"] *)
    | Me_apply of me_apply  (** [f(a, b)] *)
    | Me_switch of me_switch  (** [switch (e) { case e: m; }] *)
    | Me_error of error

  (** The forms of a module declaration. *)
  type module_form =
    | Module_with_body of module_body  (** [module m { ... }] *)
    | Functor_with_body of { params : functor_param list; body : module_body }
        (** [module f(p : S) { ... }] *)
    | Functor_declared of functor_param list
        (** [module f(p : S) : T;], without its body *)
    | Module_bound of module_expr  (** [module m = e;] *)

  (** The forms of a [using]. *)
  type using_form =
    | Using_module of path  (** [using module m;] *)
    | Using_name of path  (** [using m::a;] *)
    | Using_names of { path : path; names : Token.t list }
        (** [using m::{a, b};] *)

  (** What a type starts with, under its qualifiers and suffixes. *)
  type specifier =
    | Spec_basic of ty_basic  (** [void], [unsigned long] *)
    | Spec_name of ty_name  (** [m::Vec<int>] *)
    | Spec_struct of ty_struct  (** [struct { ... }] or [union { ... }] *)
    | Spec_enum of ty_enum
    | Spec_enum_union of ty_enum_union
    | Spec_tag of ty_tag  (** [struct m::name] *)
    | Spec_typeof of ty_typeof
    | Spec_error of error

  (** A suffix as it is written. {!ty} gives what the suffixes of a type build.
  *)
  type suffix =
    | Suffix_pointer of pointer_suffix
    | Suffix_optional of optional_suffix
    | Suffix_array of array_suffix
    | Suffix_fn of fn_suffix

  type expr =
    | Expr_lit of expr_lit
    | Expr_path of expr_path
    | Expr_paren of expr_paren
    | Expr_prefix of expr_prefix
    | Expr_postfix of expr_postfix
    | Expr_binary of expr_binary
    | Expr_cond of expr_cond
    | Expr_call of expr_call
    | Expr_index of expr_index
    | Expr_member of expr_member
    | Expr_slice of expr_slice
    | Expr_sizeof of expr_sizeof
    | Expr_alignof of expr_alignof
    | Expr_compound of expr_compound
    | Expr_cast of expr_cast
    | Expr_macro of expr_macro
    | Expr_braced of expr_braced
    | Expr_error of error

  (** What is between an array suffix's brackets. *)
  type bracket =
    | Slice  (** [[]] *)
    | Inferred  (** [[*]]: the length is the initializer's *)
    | Fixed of expr  (** [[N]] *)

  type array_length = Length of expr | Length_inferred

  (** A type's structure, outermost first. The suffixes of a type apply left to
      right, except that a run of adjacent bracket suffixes reads in C order:
      [int[3][4]] is an array of 3 arrays of 4 [int]. *)
  type ty =
    | Ty_specifier of specifier
    | Ty_qualified of { qualifiers : Token.t list; ty : ty }
        (** [const], [volatile] and [restrict] on [ty] *)
    | Ty_pointer of { suffix : pointer_suffix; pointee : ty }
    | Ty_optional of { suffix : optional_suffix; inner : ty }
    | Ty_array of { suffix : array_suffix; length : array_length; elem : ty }
    | Ty_slice of { suffix : array_suffix; elem : ty }
    | Ty_function of { suffix : fn_suffix; result : ty }

  type type_arg = Arg_type of type_ | Arg_auto of Token.t

  (** The operand of [typeof], [alignas], [sizeof] and [alignof], the type of a
      compound literal, and a macro argument. *)
  type operand =
    | Operand_type of type_
    | Operand_expr of expr
    | Operand_either of type_or_expr
        (** a path, perhaps indexed or called with arguments of the same form:
            name resolution decides *)

  (** What follows the path of a {!type_or_expr}. *)
  type neutral_group =
    | Group_index of neutral_index  (** [[e]] *)
    | Group_args of neutral_args  (** [(a, b)] *)

  (** A {!type_or_expr} read as a type. Groups apply left to right, except that
      a run of adjacent brackets reads in C order, as in {!ty}. *)
  type either_type =
    | Either_name of path
    | Either_array of { length : expr option; elem : either_type }
    | Either_function of { result : either_type; params : either_type list }

  type macro_arguments =
    | No_arguments  (** [#name] *)
    | String_argument of expr_lit  (** [#name "string"] *)
    | Arguments of operand list  (** [#name(a, T)] *)

  type stmt =
    | Stmt_decl of decl
    | Stmt_block of block
    | Stmt_return of return_stmt
    | Stmt_expr of expr_stmt
    | Stmt_assign of assign_stmt
    | Stmt_empty of empty_stmt
    | Stmt_if of if_stmt
    | Stmt_switch of switch_stmt
    | Stmt_while of while_stmt
    | Stmt_do of do_stmt
    | Stmt_for of for_stmt
    | Stmt_loop of loop_stmt
    | Stmt_break of break_stmt
    | Stmt_continue of continue_stmt
    | Stmt_defer of defer_stmt
    | Stmt_labeled of labeled_stmt
    | Stmt_error of error

  (** How a name is bound to what a case of an enum union holds. *)
  type binding =
    | Copy of Token.t  (** [.c(x)] *)
    | Pointer_to of Token.t  (** [.c( *x)] *)

  (** A label of a [switch] between modules. *)
  type case = Case of expr  (** [case e:] *) | Default  (** [default:] *)

  (** A label of a [switch] statement. *)
  type label =
    | Label_value of expr  (** [case e:] *)
    | Label_pattern of case_pattern  (** [case .c:] *)
    | Label_default  (** [default:] *)

  (** One of a list in the first or last clause of a [for]. *)
  type for_item = Item_expr of expr | Item_assign of assign_stmt

  (** The first clause of a [for]. *)
  type for_init =
    | For_declaration of decl
    | For_items of for_item list
    | For_nothing

  type member_item =
    | Member_declaration of member
    | Member_static_assert of static_assert
    | Member_error of error

  type struct_kind = Struct | Union
  type tag_kind = Tag_struct | Tag_union | Tag_enum
  type typeof_kind = Typeof | Typeof_unqual
  type designation = Designate_member of Token.t | Designate_index of expr

  type prefix_op =
    | Pre_increment
    | Pre_decrement
    | Address_of
    | Dereference
    | Plus
    | Negate
    | Bit_not
    | Not

  type postfix_op =
    | Post_increment
    | Post_decrement
    | Assert_present  (** [p!] *)

  type binary_op =
    | Mul
    | Div
    | Rem
    | Add
    | Sub
    | Shl
    | Shr
    | Lt
    | Gt
    | Le
    | Ge
    | Eq
    | Ne
    | Bit_and
    | Bit_xor
    | Bit_or
    | And
    | Or
    | Default_to  (** [p ?? q] *)

  type assign_op = Assign  (** [=] *) | Compound of binary_op  (** [+=] *)
end

open Types

(** The node under a view, and the views of a node. *)
module type CAST = sig
  val syntax : _ node -> Cst.Node.t
  val span : _ node -> Source.Span.t option
  val text : Token.t -> string

  val operator_span : _ node -> Source.Span.t option
  (** The first token of the operator of an expression or an assignment. *)

  val expr_syntax : expr -> Cst.Node.t
  val expr_span : expr -> Source.Span.t option

  val stmt_attributes : stmt -> attr_spec list
  (** The attributes written before a statement. *)

  val file : Cst.Node.t -> file option
  val decl : Cst.Node.t -> decl option
  val type_ : Cst.Node.t -> type_ option
  val path : Cst.Node.t -> path option
  val specifier : Cst.Node.t -> specifier option
  val module_type : Cst.Node.t -> module_type option
  val module_expr : Cst.Node.t -> module_expr option
  val suffix : Cst.Node.t -> suffix option
  val expr : Cst.Node.t -> expr option
  val stmt : Cst.Node.t -> stmt option

  val find_all : (Cst.Node.t -> 'a option) -> Cst.Node.t -> 'a list
  (** Every node under the given one, itself included, that the function views,
      in source order. *)
end

(** A file, attributes and declarations. *)
module type DECL_VIEWS = sig
  module File : sig
    val decls : file -> decl list
  end

  module Attr_spec : sig
    val attrs : attr_spec -> attr list
  end

  module Attr : sig
    val prefix : attr -> Token.t option
    (** [gnu] in [gnu::packed] *)

    val name : attr -> Token.t option

    val arguments : attr -> Token.t list option
    (** The tokens between the parentheses, when there are parentheses. *)
  end

  module Attr_decl : sig
    val attributes : attr_decl -> attr_spec list
  end

  module Alignas : sig
    val operand : alignas -> operand option
  end

  module Type_def : sig
    val attributes : type_def -> attr_spec list
    val name : type_def -> Token.t option
    val type_params : type_def -> type_param list

    val ty : type_def -> type_ option
    (** [None] for an abstract type, [type N;]. *)
  end

  module Type_param : sig
    val name : type_param -> Token.t option
  end

  module Var_decl : sig
    val attributes : var_decl -> attr_spec list

    val specifiers : var_decl -> Token.t list
    (** [static], [extern], [constexpr], [auto] and the other C23 storage-class
        and function specifiers, as written. *)

    val is_extern : var_decl -> bool
    val alignas : var_decl -> alignas list

    val qualifiers : var_decl -> Token.t list
    (** Those beside an [auto] that stands for the type, as in
        [const auto x = 1;]. Those of a type that is written are in [ty]. *)

    val ty : var_decl -> type_ option
    (** [None] when the type is inferred, as in C23's [auto x = 1;]. *)

    val variables : var_decl -> variable list
  end

  module Variable : sig
    val name : variable -> Token.t option
    val initializer_ : variable -> expr option
  end

  module Fn_decl : sig
    val attributes : fn_decl -> attr_spec list
    val specifiers : fn_decl -> Token.t list
    val is_extern : fn_decl -> bool
    val alignas : fn_decl -> alignas list
    val result : fn_decl -> type_ option
    val name : fn_decl -> Token.t option
    val type_params : fn_decl -> type_param list
    val params : fn_decl -> param list

    val variadic : fn_decl -> Token.t option
    (** The [...], which is reported as not supported yet. *)

    val body : fn_decl -> block option
  end

  module Param : sig
    val attributes : param -> attr_spec list
    val ty : param -> type_ option
    val name : param -> Token.t option
  end

  module Static_assert : sig
    val condition : static_assert -> expr option
    val message : static_assert -> Token.t option
  end

  module Macro_decl : sig
    val attributes : macro_decl -> attr_spec list
    val invocation : macro_decl -> expr_macro option
  end
end

(** Modules, module types and module expressions. *)
module type MODULE_VIEWS = sig
  module Module_decl : sig
    val attributes : module_decl -> attr_spec list
    val name : module_decl -> Token.t option

    val params : module_decl -> functor_param list option
    (** [None] when the module is not a functor. *)

    val ascription : module_decl -> module_ascription option

    val form : module_decl -> module_form option
    (** [None] when the declaration has no body and no module expression and is
        not a functor. *)
  end

  module Module_body : sig
    val decls : module_body -> decl list
  end

  module Functor_param : sig
    val name : functor_param -> Token.t option
    val module_type : functor_param -> module_type option
  end

  module Module_ascription : sig
    val module_type : module_ascription -> module_type option
  end

  module Module_type_decl : sig
    val attributes : module_type_decl -> attr_spec list
    val name : module_type_decl -> Token.t option

    val module_type : module_type_decl -> module_type option
    (** [Mt_body] for [module type S { ... }]. *)
  end

  module Using_decl : sig
    val attributes : using_decl -> attr_spec list
    val form : using_decl -> using_form option
  end

  module Mt_path : sig
    val path : mt_path -> path option
  end

  module Mt_with : sig
    val path : mt_with -> path option
    val bindings : mt_with -> type_binding list
  end

  module Type_binding : sig
    val name : type_binding -> Token.t option
    val ty : type_binding -> type_ option
  end

  module Mt_body : sig
    val decls : mt_body -> decl list
  end

  module Me_path : sig
    val path : me_path -> path option
  end

  module Me_apply : sig
    val functor_ : me_apply -> path option
    val args : me_apply -> path list
  end

  module Me_switch : sig
    val condition : me_switch -> expr option
    val cases : me_switch -> module_case list
  end

  module Module_case : sig
    val case : module_case -> case option
    val module_ : module_case -> module_expr option
  end
end

(** Types and what is read as a type or an expression. *)
module type TYPE_VIEWS = sig
  module Type : sig
    val specifier : type_ -> specifier option

    val structure : type_ -> ty option
    (** What the type is. [None] when it has no specifier. *)

    val enumerators : type_ -> enumerator list
    (** Those of every [enum] body in the type, whose names are declared where
        the type is. A body in a function type is not among them. *)
  end

  module Ty_basic : sig
    val keywords : ty_basic -> Token.t list
  end

  module Path : sig
    val segments : path -> Token.t list
  end

  module Ty_name : sig
    val path : ty_name -> path option
    val args : ty_name -> type_arg list
  end

  module Ty_struct : sig
    val kind : ty_struct -> struct_kind option
    val members : ty_struct -> member_item list
  end

  module Member : sig
    val attributes : member -> attr_spec list
    val alignas : member -> alignas list
    val ty : member -> type_ option

    val declarators : member -> member_declarator list
    (** Empty for an anonymous struct or union member. *)
  end

  module Member_declarator : sig
    val name : member_declarator -> Token.t option
    (** [None] for an unnamed bit-field. *)

    val width : member_declarator -> expr option
  end

  module Ty_enum : sig
    val underlying : ty_enum -> type_ option
    val enumerators : ty_enum -> enumerator list
  end

  module Enumerator : sig
    val name : enumerator -> Token.t option
    val attributes : enumerator -> attr_spec list
    val value : enumerator -> expr option
  end

  module Ty_enum_union : sig
    val underlying : ty_enum_union -> type_ option
    val members : ty_enum_union -> member_item list
  end

  module Ty_tag : sig
    val kind : ty_tag -> tag_kind option
    val path : ty_tag -> path option
  end

  module Ty_typeof : sig
    val kind : ty_typeof -> typeof_kind option
    val operand : ty_typeof -> operand option
  end

  module Array_suffix : sig
    val bracket : array_suffix -> bracket
  end

  module Fn_suffix : sig
    val params : fn_suffix -> param list
    val variadic : fn_suffix -> Token.t option
  end

  module Type_or_expr : sig
    val path : type_or_expr -> path option

    val groups : type_or_expr -> neutral_group list
    (** In source order. *)

    val as_type : type_or_expr -> either_type option
    (** [f(x)[3]] as an array of 3 functions that take an [x] and return an [f].
        [None] when the path is missing. *)

    val as_expr : type_or_expr -> expr option
    (** [f(x)[3]] as the call [f(x)], indexed: what the parser gives where only
        an expression can be. Its nodes are in a tree of their own, with the
        tokens of this one. *)
  end

  module Neutral_index : sig
    val expr : neutral_index -> expr option
  end

  module Neutral_args : sig
    val args : neutral_args -> type_or_expr list
  end
end

(** Statements. *)
module type STMT_VIEWS = sig
  module Block : sig
    val attributes : block -> attr_spec list
    val stmts : block -> stmt list
  end

  module Return_stmt : sig
    val value : return_stmt -> expr option
  end

  module Expr_stmt : sig
    val expr : expr_stmt -> expr option
    (** A macro invocation that expands to a statement is one of these too. *)
  end

  module Assign_stmt : sig
    val target : assign_stmt -> expr option
    val op : assign_stmt -> assign_op option
    val value : assign_stmt -> expr option
  end

  module Cond_header : sig
    val declaration : cond_header -> decl option
    (** [int n = f();] in [if (int n = f(); n > 0)], and [T*? p = g()] in
        [if (T*? p = g())]. *)

    val condition : cond_header -> expr option
    (** [None] when the declared variable is the condition. *)
  end

  module If_stmt : sig
    val header : if_stmt -> cond_header option
    val then_ : if_stmt -> stmt option
    val else_ : if_stmt -> stmt option
  end

  module Switch_stmt : sig
    val header : switch_stmt -> cond_header option
    val clauses : switch_stmt -> case_clause list
  end

  module Case_clause : sig
    val labels : case_clause -> case_label list
    (** Several labels share the body. *)

    val body : case_clause -> stmt list
  end

  module Case_label : sig
    val attributes : case_label -> attr_spec list
    val label : case_label -> label option
  end

  module Case_pattern : sig
    val name : case_pattern -> Token.t option
    val binding : case_pattern -> binding option
  end

  module While_stmt : sig
    val header : while_stmt -> cond_header option
    val body : while_stmt -> stmt option
  end

  module Do_stmt : sig
    val body : do_stmt -> stmt option
    val header : do_stmt -> cond_header option
  end

  module For_stmt : sig
    val init : for_stmt -> for_init option
    val condition : for_stmt -> expr option
    val step : for_stmt -> for_item list
    val body : for_stmt -> stmt option
  end

  module Loop_stmt : sig
    val body : loop_stmt -> block option
  end

  module Break_stmt : sig
    val label : break_stmt -> Token.t option
  end

  module Continue_stmt : sig
    val label : continue_stmt -> Token.t option
  end

  module Defer_stmt : sig
    val body : defer_stmt -> stmt option
  end

  module Labeled_stmt : sig
    val label : labeled_stmt -> Token.t option
    val body : labeled_stmt -> stmt option
  end
end

(** Expressions. *)
module type EXPR_VIEWS = sig
  module Expr_lit : sig
    val tokens : expr_lit -> Token.t list
    (** One token, or several adjacent string literals. *)
  end

  module Expr_path : sig
    val path : expr_path -> path option

    val type_args : expr_path -> type_arg list option
    (** [f::<int, auto>]: [None] when there is no [::<]. *)
  end

  module Expr_paren : sig
    val inner : expr_paren -> expr option

    val as_type : expr_paren -> type_or_expr option
    (** What [(T)] is if [T] names a type, as in the cast [(T)(x)], which has
        the tree of a call. *)
  end

  module Expr_prefix : sig
    val op : expr_prefix -> prefix_op option
    val operand : expr_prefix -> expr option
  end

  module Expr_postfix : sig
    val op : expr_postfix -> postfix_op option
    val operand : expr_postfix -> expr option
  end

  module Expr_binary : sig
    val lhs : expr_binary -> expr option
    val op : expr_binary -> binary_op option
    val rhs : expr_binary -> expr option
  end

  module Expr_cond : sig
    val condition : expr_cond -> expr option
    val then_ : expr_cond -> expr option
    val else_ : expr_cond -> expr option
  end

  module Expr_call : sig
    val callee : expr_call -> expr option
    val args : expr_call -> expr list
  end

  module Expr_index : sig
    val base : expr_index -> expr option
    val index : expr_index -> expr option
  end

  module Expr_member : sig
    val base : expr_member -> expr option
    val name : expr_member -> Token.t option
  end

  module Expr_slice : sig
    val base : expr_slice -> expr option

    val low : expr_slice -> expr option
    (** [None] in [xs[..b]]. *)

    val high : expr_slice -> expr option
    (** [None] in [xs[a..]]. *)
  end

  module Expr_sizeof : sig
    val operand : expr_sizeof -> operand option
    (** [sizeof e] and [sizeof (x)[0]] have an expression. [sizeof(x)] is
        [Operand_either]. *)
  end

  module Expr_alignof : sig
    val operand : expr_alignof -> operand option
  end

  module Expr_compound : sig
    val ty : expr_compound -> operand option
    (** [Operand_type], or [Operand_either] for [(T){ ... }] and
        [(T[2]){ ... }]. Only a type is meaningful here: the parser cannot tell
        which a name is, so this returns the tree as it is, and name resolution
        rejects an operand that is not a type. *)

    val initializer_ : expr_compound -> expr_braced option
  end

  module Expr_cast : sig
    val ty : expr_cast -> operand option
    (** As {!Expr_compound.ty}. *)

    val operand : expr_cast -> expr option
  end

  module Expr_macro : sig
    val name : expr_macro -> Token.t option
    (** The [#name] token. *)

    val arguments : expr_macro -> macro_arguments
  end

  module Expr_braced : sig
    val items : expr_braced -> init_item list
  end

  module Init_item : sig
    val designators : init_item -> designator list
    val value : init_item -> expr option
  end

  module Designator : sig
    val designation : designator -> designation option
  end
end

module type S = sig
  include module type of struct
    include Types
  end

  include CAST
  include DECL_VIEWS
  include MODULE_VIEWS
  include TYPE_VIEWS
  include STMT_VIEWS
  include EXPR_VIEWS
end
