(** The types of [Ast] and the functions on them. [ast.mli] explains what a view
    is. A picture above each module shows the source that it is a view of: a
    name under a part of the source is the function that gives that part. *)

module Types = struct
  type 'k node = 'k View.t
  (** A node of the tree, with its kind in the type. An [if_stmt] is a
      [Cst.Node.t] whose kind is [IfStmt], so `If_stmt.header` cannot be called
      with a node of another kind. *)

  (* A name for the nodes of each kind. The functions that find the parts of a
     [fn_decl] are in the module [Fn_decl], and so on. *)

  (* Declarations *)

  type file = [ `File ] node

  type error = [ `Error ] node
  (** What the parser could not read, or a construct that it rejects. It has
      been reported, so a later phase passes over it. *)

  type type_def = [ `Type_def ] node
  type var_decl = [ `Var_decl ] node
  type variable = [ `Variable ] node
  type fn_decl = [ `Fn_decl ] node
  type type_param = [ `Type_param ] node
  type param = [ `Param ] node
  type static_assert = [ `Static_assert ] node
  type macro_decl = [ `Macro_decl ] node
  type attr_decl = [ `Attr_decl ] node

  (* Modules *)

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

  (* Attributes *)

  type attr_spec = [ `Attr_spec ] node
  type attr = [ `Attr ] node
  type alignas = [ `Alignas ] node

  (* Types *)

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

  (* Statements *)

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

  (* Expressions *)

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

  (** What a file, a module body or a module type holds. In a function body a
      declaration is a statement, [Stmt_decl]. *)
  type decl =
    | Decl_type of type_def  (** [type Meters = int;] *)
    | Decl_var of var_decl  (** [int x = 1, y;] *)
    | Decl_fn of fn_decl
        (** [int f(int x);], or a definition when it has a body *)
    | Decl_static_assert of static_assert  (** [static_assert(e, "message");] *)
    | Decl_macro of macro_decl
        (** [#name(args);] where a declaration is expected *)
    | Decl_attr of attr_decl  (** [[[a]];], attributes that stand alone *)
    | Decl_module of module_decl
        (** a module or a functor: [module m { ... }] *)
    | Decl_module_type of module_type_decl  (** [module type S { ... }] *)
    | Decl_using of using_decl  (** [using m::a;] *)
    | Decl_error of error

  (** A module type, as after the `:` in [module m : S { ... }]. *)
  type module_type =
    | Mt_path of mt_path  (** [m::S] *)
    | Mt_with of mt_with  (** [S<N = T>] *)
    | Mt_body of mt_body  (** [{ ... }], written in place *)
    | Mt_error of error

  (** What a module can be bound to, as after the `=` in [module m = e;]. *)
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
    | Module_declared  (** [module m : S;] *)

  (** The forms of a `using`. *)
  type using_form =
    | Using_module of path  (** [using module m;] *)
    | Using_name of path  (** [using m::a;], where the path is all of [m::a] *)
    | Using_names of { path : path; names : Token.t list }
        (** [using m::{a, b};], where the path is [m] *)

  (** What a type starts with, under its qualifiers and suffixes: the `char` of
      [const char*[]]. *)
  type specifier =
    | Spec_basic of ty_basic  (** [void], [unsigned long] *)
    | Spec_name of ty_name  (** [m::Vec<int>] *)
    | Spec_struct of ty_struct  (** [struct { ... }] or [union { ... }] *)
    | Spec_enum of ty_enum  (** [enum { A, B }] *)
    | Spec_enum_union of ty_enum_union  (** [enum union { float circle; }] *)
    | Spec_tag of ty_tag  (** [struct m::name], a tag of a C header *)
    | Spec_typeof of ty_typeof  (** [typeof(e)] *)
    | Spec_error of error

  (** A suffix as it is written. {!ty} gives what the suffixes of a type build.
  *)
  type suffix =
    | Suffix_pointer of pointer_suffix  (** [*] *)
    | Suffix_optional of optional_suffix  (** [?] *)
    | Suffix_array of array_suffix  (** [[N]], [[*]] or [[]] *)
    | Suffix_fn of fn_suffix  (** [(char* s, int n)] *)

  (** An expression. Parentheses are a node of their own, so the tree still has
      what was written. *)
  type expr =
    | Expr_lit of expr_lit  (** [1], ['a'], ["a" "b"] *)
    | Expr_path of expr_path  (** [x], [m::x], [f::<int>] *)
    | Expr_paren of expr_paren  (** [(e)] *)
    | Expr_prefix of expr_prefix  (** [-x], [&x], [++x] *)
    | Expr_postfix of expr_postfix  (** [x++], [p!] *)
    | Expr_binary of expr_binary  (** [a + b], [a && b], [p ?? q] *)
    | Expr_cond of expr_cond  (** [a ? b : c] *)
    | Expr_call of expr_call
        (** [f(a, b)], and [(T)(x)], see {!Expr_paren.as_type_or_expr} *)
    | Expr_index of expr_index  (** [xs[i]] *)
    | Expr_member of expr_member  (** [p.x] *)
    | Expr_slice of expr_slice  (** [xs[a..b]] *)
    | Expr_sizeof of expr_sizeof  (** [sizeof(int)], [sizeof e] *)
    | Expr_alignof of expr_alignof  (** [alignof(int)] *)
    | Expr_compound of expr_compound  (** [(Point){ 1, 2 }] *)
    | Expr_cast of expr_cast  (** [(int)e] *)
    | Expr_macro of expr_macro  (** [#line], [#to_enum(T, e)] *)
    | Expr_braced of expr_braced  (** [{ 1, 2 }], only as an initializer *)
    | Expr_error of error

  (** What is between the brackets of an array suffix. *)
  type bracket =
    | Slice  (** [[]] *)
    | Inferred  (** [[*]]: the length is the initializer's *)
    | Fixed of expr  (** [[N]] *)

  (** The length of a [Ty_array]. *)
  type array_length =
    | Length of expr  (** [[N]] *)
    | Length_inferred  (** [[*]] *)

  (** The structure of a type, outermost first. It is not a view:
      {!Type.structure} computes it.

      In the source a type is a flat row, and the last suffix is the outermost:

      {v
      const int[3][4]* const? grid;

      Ty_optional                 ?
        Ty_qualified              const, after the *
          Ty_pointer              *
            Ty_array              [3]
              Ty_array            [4]
                Ty_qualified      const, before int
                  Ty_specifier    int
      v}

      This reads as an optional `const` pointer to an array of 3 arrays of 4
      `const int`. The rules are:

      - Suffixes apply from left to right, each to all that is before it.
      - Brackets next to each other are in C's order: the first is the outer
        array.
      - A qualifier is on what is to its left, or on the specifier if it is
        first. *)
  type ty =
    | Ty_specifier of specifier
    | Ty_qualified of { qualifiers : Token.t list; ty : ty }
        (** [const], [volatile] and [restrict] on [ty] *)
    | Ty_pointer of { suffix : pointer_suffix; pointee : ty }  (** [T*] *)
    | Ty_optional of { suffix : optional_suffix; inner : ty }
        (** [T?], as in [T*?] *)
    | Ty_array of { suffix : array_suffix; length : array_length; elem : ty }
        (** [T[N]] or [T[*]] *)
    | Ty_slice of { suffix : array_suffix; elem : ty }  (** [T[]] *)
    | Ty_function of { suffix : fn_suffix; result : ty }
        (** [T(char*, int)]: the parameters are in [suffix] *)

  (** A type argument, as each of the two in [Pair<int, auto>]. *)
  type type_arg = Arg_type of type_ | Arg_auto of Token.t

  (** What stands where either a type or an expression can be: the operand of
      `typeof`, `alignas`, `sizeof` and `alignof`, the type of a cast or of a
      compound literal, and an argument of a macro.

      {v
      sizeof(int[4])    Operand_type
      sizeof(x + 1)     Operand_expr
      sizeof(x)         Operand_type_or_expr: x can be a type or a variable
      v} *)
  type operand =
    | Operand_type of type_
    | Operand_expr of expr
    | Operand_type_or_expr of type_or_expr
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

  (** What follows the name of a macro. *)
  type macro_arguments =
    | No_arguments  (** [#name] *)
    | String_argument of expr_lit  (** [#name "string"] *)
    | Arguments of operand list
        (** [#name(a, T)], and [Arguments []] for [#name()] *)

  (** A statement, or anything else that a block holds. *)
  type stmt =
    | Stmt_decl of decl  (** [int x = 1;] *)
    | Stmt_block of block  (** [{ ... }] *)
    | Stmt_return of return_stmt  (** [return e;] *)
    | Stmt_expr of expr_stmt  (** [f();] *)
    | Stmt_assign of assign_stmt
        (** [x += 1;]: an assignment is not an expression *)
    | Stmt_empty of empty_stmt  (** [;] *)
    | Stmt_if of if_stmt  (** [if (e) s else s] *)
    | Stmt_switch of switch_stmt  (** [switch (e) { case 1: s }] *)
    | Stmt_while of while_stmt  (** [while (e) s] *)
    | Stmt_do of do_stmt  (** [do s while (e);] *)
    | Stmt_for of for_stmt  (** [for (int i = 0; i < n; i++) s] *)
    | Stmt_loop of loop_stmt  (** [loop { ... }] *)
    | Stmt_break of break_stmt  (** [break;] or [break outer;] *)
    | Stmt_continue of continue_stmt  (** [continue;] or [continue outer;] *)
    | Stmt_defer of defer_stmt  (** [defer s] *)
    | Stmt_labeled of labeled_stmt  (** [outer: while (e) s] *)
    | Stmt_error of error

  (** How a name is bound to what a case of an enum union holds. *)
  type binding =
    | Copy of Token.t  (** [.c(x)] *)
    | Pointer_to of Token.t  (** [.c( *x)] *)

  (** A label of a `switch` between modules. *)
  type case = Case of expr  (** [case e:] *) | Default  (** [default:] *)

  (** A label of a `switch` statement. *)
  type label =
    | Label_value of expr  (** [case e:] *)
    | Label_pattern of case_pattern  (** [case .c:] *)
    | Label_default  (** [default:] *)

  (** One of a list in the first or last clause of a `for`. *)
  type for_item =
    | Item_expr of expr  (** [i++] *)
    | Item_assign of assign_stmt  (** [i += 1] *)

  (** The first clause of a `for`. *)
  type for_init =
    | For_declaration of decl  (** [int i = 0;] *)
    | For_items of for_item list  (** [i = 0, j = 1;] *)
    | For_nothing  (** [;] *)

  (** What the braces of a `struct`, a `union` or an `enum union` hold. *)
  type member_item =
    | Member_declaration of member  (** [int x, y;] *)
    | Member_static_assert of static_assert  (** [static_assert(e);] *)
    | Member_error of error

  (** Which of the two a [Ty_struct] is: [struct { ... }] or [union { ... }]. *)
  type struct_kind = Struct | Union

  (** The keyword before a tag of a C header, as in `struct m::name`. *)
  type tag_kind = Tag_struct | Tag_union | Tag_enum

  type typeof_kind = Typeof | Typeof_unqual

  (** What an initializer in braces names. *)
  type designation =
    | Designate_member of Token.t  (** [.x] *)
    | Designate_index of expr  (** [[0]] *)

  type prefix_op =
    | Pre_increment  (** [++x] *)
    | Pre_decrement  (** [--x] *)
    | Address_of  (** [&x] *)
    | Dereference  (** [*p] *)
    | Plus  (** [+x] *)
    | Negate  (** [-x] *)
    | Bit_not  (** [~x] *)
    | Not  (** [!x] *)

  type postfix_op =
    | Post_increment  (** [x++] *)
    | Post_decrement  (** [x--] *)
    | Assert_present  (** [p!] *)

  type binary_op =
    | Arithmetic of Operator.arith  (** [a + b], [a << b], [a & b] *)
    | Comparison of Operator.compare  (** [a < b], [a == b] *)
    | Logical_and  (** [a && b] *)
    | Logical_or  (** [a || b] *)
    | Null_coalesce  (** [p ?? q] *)

  type assign_op =
    | Assign  (** [=] *)
    | Op_assign of Operator.arith  (** [+=] *)
end

open Types

(** Going from a node of the tree to a view of it, and back.

    A cast such as [expr node] looks at the kind of [node] and picks the
    constructor:

    {v
    kind of node   decl node       stmt node       expr node
    -------------  --------------  --------------  --------------
    VarDecl        Decl_var _      Stmt_decl _     None
    IfStmt         None            Stmt_if _       None
    EBinary        None            None            Expr_binary _
    ErrorTree      Decl_error _    Stmt_error _    Expr_error _
    v}

    What could not be read may have been anything, so each cast but [suffix],
    [type_], [path] and [file] takes an `ErrorTree` for its own. *)
module type CAST = sig
  val syntax : _ node -> Cst.Node.t
  (** [syntax view] is the node under [view]. *)

  val span : _ node -> Source.Span.t option
  (** [span view] is the part of the source from the first token of [view] to
      its last. It is [None] if no token is in it, as for the missing expression
      in `return a + ;`. *)

  val text : Token.t -> string
  (** [text token] is the text of [token]. For a name it is the name itself,
      without the backticks of a raw identifier. *)

  val operator_span : _ node -> Source.Span.t option
  (** [operator_span view] is the first token that is directly in the node of
      [view], and not in a node inside it. That is the operator of an expression
      or of an assignment:

      {v
      written       first token in the node
      ------------  -----------------------
      a + b         +
      a >> b        the first of the two >
      x += 1;       +=
      c ? a : b     ?
      a[i]          [
      (int)a        (
      v}

      It is [None] if there is no such token. A call `f(x)` has none, as its
      parentheses are in a node of their own. *)

  val expr_syntax : expr -> Cst.Node.t
  (** [expr_syntax e] is the node under [e], whichever form [e] has. *)

  val expr_span : expr -> Source.Span.t option
  (** [expr_span e] is the part of the source that [e] covers, as {!span} gives
      it. *)

  val module_expr_span : module_expr -> Source.Span.t option
  (** [module_expr_span e] is the part of the source that [e] covers: `b::t` in
      `module s = b::t;`. *)

  val stmt_attributes : stmt -> attr_spec list
  (** [stmt_attributes s] is the attributes written before the statement [s], as
      the `[[a]]` of `[[a]] return 1;`. *)

  val file : Cst.Node.t -> file option
  (** [file node] is [node] as a file, which the root of every parsed tree is.
      It is [None] for any other kind. *)

  val decl : Cst.Node.t -> decl option
  (** [decl node] is [node] as a declaration, and [None] if it is not one. *)

  val type_ : Cst.Node.t -> type_ option
  (** [type_ node] is [node] as a whole type, with its qualifiers and suffixes.
      It is [None] for a part of one, such as a specifier. *)

  val path : Cst.Node.t -> path option
  (** [path node] is [node] as a path, such as `m::x`. It is [None] for an
      expression that is only a path, whose child the path is. *)

  val specifier : Cst.Node.t -> specifier option
  (** [specifier node] is [node] as what a type starts with, such as `unsigned
      int`, and [None] if it is not that. *)

  val module_type : Cst.Node.t -> module_type option
  (** [module_type node] is [node] as a module type, and [None] if it is not
      one. *)

  val module_expr : Cst.Node.t -> module_expr option
  (** [module_expr node] is [node] as what a module can be bound to, and [None]
      if it is not that. A macro invocation is one, for `#include "name"`. *)

  val suffix : Cst.Node.t -> suffix option
  (** [suffix node] is [node] as one suffix of a type, and [None] if it is not
      one. *)

  val expr : Cst.Node.t -> expr option
  (** [expr node] is [node] as an expression, and [None] if it is not one. *)

  val stmt : Cst.Node.t -> stmt option
  (** [stmt node] is [node] as a statement, and [None] if it is not one. A
      declaration is one too, as a [Stmt_decl]. *)

  val find_all : (Cst.Node.t -> 'a option) -> Cst.Node.t -> 'a list
  (** [find_all f node] is what [f] gives for [node] and for every node inside
      it, at any depth, in the order of the source. Nodes for which [f] is
      [None] are left out, but what is inside them is not.

      [find_all expr node] is thus every expression in [node]. For `a + b` that
      is `a + b`, `a` and `b`. The `x` of `sizeof(x)` is not among them, as it
      is a {!type_or_expr}. *)
end

(** A file, attributes and declarations. *)
module type DECL_VIEWS = sig
  (** All that is in one `.clm` or `.clmi` file. *)
  module File : sig
    val decls : file -> decl list
  end

  (** A pair of double brackets, as in C23. A declaration can have several.

      {v
      [[nodiscard, gnu::packed]]
        |
        attrs: two of them
      v} *)
  module Attr_spec : sig
    val attrs : attr_spec -> attr list
  end

  (** One attribute.

      {v
      gnu::format(printf, 1, 2)
      |    |      |
      |    name   arguments: five tokens
      prefix
      v} *)
  module Attr : sig
    val prefix : attr -> Token.t option
    (** [prefix attr] is the `gnu` of `gnu::packed`, and [None] for `packed`
        alone. *)

    val name : attr -> Token.t option
    (** [name attr] is the `packed` of `gnu::packed` or of `packed`. It is
        [None] if nothing follows the `::`. *)

    val arguments : attr -> Token.t list option
    (** [arguments attr] is the tokens between the parentheses, commas included.
        It is [None] without parentheses, and [Some []] for `a()`. They are not
        parsed, as each attribute has its own form. *)
  end

  (** Attributes that stand alone. In a function body `[[fallthrough]];` is one.

      {v
      [[a, b]] [[c]];
      |
      attributes: two of them
      v} *)
  module Attr_decl : sig
    val attributes : attr_decl -> attr_spec list
  end

  (** An alignment, in bytes or as that of a type: `alignas(16)` or
      `alignas(long)`.

      {v
      alignas(16)
              |
              operand
      v} *)
  module Alignas : sig
    val operand : alignas -> operand option
  end

  (** A name for a type.

      {v
      [[a]] type Pair<A, B> = struct { A first; B second; };
      |          |    |       |
      |          |    |       ty
      |          |    type_params
      |          name
      attributes
      v} *)
  module Type_def : sig
    val attributes : type_def -> attr_spec list
    val name : type_def -> Token.t option
    val type_params : type_def -> type_param list

    val ty : type_def -> type_ option
    (** [ty def] is [None] for an abstract type, `type N;`. For `type N = ;`,
        which is an error, it is a type for which {!Type.structure} is [None].
    *)
  end

  (** One of the `A` and `B` in `type Pair<A, B>`. *)
  module Type_param : sig
    val name : type_param -> Token.t option
  end

  (** One declaration of one or more variables. They all have the same type, as
      the `*` belongs to the type and not to a name.

      {v
      [[a]] static alignas(16) const int* p = q, r;
      |     |      |           |          |
      |     |      alignas     ty         variables: p and r
      |     storage_specifiers
      attributes
      v}

      With `auto` there is no type:

      {v
      static const auto x = 1;
      |      |          |
      |      |          variables
      |      qualifiers
      storage_specifiers: static and auto
      v} *)
  module Var_decl : sig
    val attributes : var_decl -> attr_spec list

    val storage_specifiers : var_decl -> Token.t list
    (** [storage_specifiers decl] is `static`, `extern`, `constexpr`, `auto` and
        the other C23 storage-class and function specifiers, as written. *)

    val is_extern : var_decl -> bool
    (** [is_extern decl] is whether `extern` is one of the
        {!storage_specifiers}. *)

    val is_constexpr : var_decl -> bool
    (** [is_constexpr decl] is whether `constexpr` is one of the
        {!storage_specifiers}, which makes [decl] declare constants, as in
        `constexpr int LIMIT = 64;`. *)

    val alignas : var_decl -> alignas list

    val qualifiers : var_decl -> Token.t list
    (** [qualifiers decl] is those beside an `auto` that stands for the type.
        Those of a type that is written are in [ty], so this is empty for `const
        int x = 1;`. *)

    val ty : var_decl -> type_ option
    (** [ty decl] is [None] when the type is inferred, as in C23's `auto x =
        1;`. *)

    val variables : var_decl -> variable list
  end

  (** One of the variables of a {!Var_decl}.

      {v
      x = 1
      |   |
      |   initializer_
      name
      v} *)
  module Variable : sig
    val name : variable -> Token.t option
    (** [name variable] is [None] only where the name is missing, as in `int =
        3;`. *)

    val initializer_ : variable -> expr option
    (** [initializer_ variable] is [None] if there is no `=`. In `int x = ;` it
        is an [Expr_error]. *)
  end

  (** A function: declared if it ends with `;`, and defined if it has a body.

      {v
      [[a]] static int* find<T>(int* xs, T key) { return xs; }
      |     |      |    |    |  |               |
      |     |      |    |    |  params          body
      |     |      |    |    type_params
      |     |      |    name
      |     |      result
      |     storage_specifiers
      attributes
      v} *)
  module Fn_decl : sig
    val attributes : fn_decl -> attr_spec list
    val storage_specifiers : fn_decl -> Token.t list

    val is_extern : fn_decl -> bool
    (** [is_extern decl] is whether `extern` is one of the
        {!storage_specifiers}. *)

    val is_constexpr : fn_decl -> bool
    (** [is_constexpr decl] is whether `constexpr` is one of the
        {!storage_specifiers}, which lets the function be called where a
        constant is needed. *)

    val alignas : fn_decl -> alignas list
    val result : fn_decl -> type_ option
    val name : fn_decl -> Token.t option
    val type_params : fn_decl -> type_param list

    val params : fn_decl -> param list
    (** [params decl] is the parameters, without a final `...`. For C's `int
        f(void)` it is one parameter of type `void` with no name. *)

    val variadic : fn_decl -> Token.t option
    (** [variadic decl] is the `...`, which is reported as not supported yet. *)

    val body : fn_decl -> block option
    (** [body decl] is [None] for `int f(int x);`. *)
  end

  (** A parameter of a function, or of a function type.

      {v
      [[maybe_unused]] const int* p
      |                |          |
      attributes       ty         name
      v} *)
  module Param : sig
    val attributes : param -> attr_spec list
    val ty : param -> type_ option

    val name : param -> Token.t option
    (** [name param] is [None] if it was left out, as in `int f(int);`. *)
  end

  (** A check at compile time.

      {v
      static_assert(sizeof(int) == 4, "int is not 32 bits");
                    |                 |
                    condition         message
      v} *)
  module Static_assert : sig
    val condition : static_assert -> expr option

    val message : static_assert -> Token.t option
    (** [message check] is [None] if it was left out. *)
  end

  (** A macro invocation where a declaration is expected.

      {v
      [[a]] #error "unsupported";
      |     |
      |     invocation
      attributes
      v} *)
  module Macro_decl : sig
    val attributes : macro_decl -> attr_spec list
    val invocation : macro_decl -> expr_macro option
  end
end

(** Modules, module types and module expressions. *)
module type MODULE_VIEWS = sig
  (** A module or a functor, which is a module with parameters.

      {v
      [[a]] module map(Key : KEY) : MAP { type T = Key::T; }
      |            |   |          |     |
      attributes   |   params     |     body, in form
                   name           ascription
      v}

      What the module is, after its name and its module type, is its [form]:

      {v
      module m { int x; }          Module_with_body
      module f(p : S) { int x; }   Functor_with_body
      module f(p : S) : T;         Functor_declared
      module m = a::b;             Module_bound
      v} *)
  module Module_decl : sig
    val attributes : module_decl -> attr_spec list
    val name : module_decl -> Token.t option

    val params : module_decl -> functor_param list option
    (** [params decl] is [None] when the module is not a functor. For
        [module f() { }], which is an error, it is [Some []]. *)

    val parameters_span : module_decl -> Source.Span.t option
    (** [parameters_span decl] is where the parameters of a functor are, with
        their parentheses: `(p : S)` in [module f(p : S) { }]. It is [None] when
        the module is not a functor. *)

    val ascription : module_decl -> module_ascription option
    (** [ascription decl] is the `: MAP`, which says what the module shows to
        others. It is [None] if it was left out. *)

    val form : module_decl -> module_form option
    (** [form decl] is [None] when the declaration does not say what the module
        is, which the parser has reported: `module m;`, or a header with
        something else after it, as `module f(p : S) : T R;`. *)
  end

  (** What is between the braces of a module. *)
  module Module_body : sig
    val decls : module_body -> decl list
  end

  (** A parameter of a functor: a module, and the module type that it must have.

      {v
      Key : KEY
      |     |
      name  module_type
      v} *)
  module Functor_param : sig
    val name : functor_param -> Token.t option
    val module_type : functor_param -> module_type option
  end

  (** The `: S` of `module m : S`. *)
  module Module_ascription : sig
    val module_type : module_ascription -> module_type option
  end

  (** A name for a module type. It is written in one of two ways:

      {v
      [[a]] module type S { type T; }
      |                 | |
      attributes        | module_type, an Mt_body
                        name

      module type C = m::S;
                  |   |
                  |   module_type, an Mt_path
                  name
      v} *)
  module Module_type_decl : sig
    val attributes : module_type_decl -> attr_spec list
    val name : module_type_decl -> Token.t option
    val module_type : module_type_decl -> module_type option
  end

  (** A `using`, which gives names of a module without the `m::` before them.
      {!using_form} has its three forms. *)
  module Using_decl : sig
    val attributes : using_decl -> attr_spec list

    val form : using_decl -> using_form option
    (** [form decl] is [None] if there is no path, as in `using ;`. *)
  end

  (** A module type that is named: `m::S`. *)
  module Mt_path : sig
    val path : mt_path -> path option
  end

  (** A module type with some of its types filled in.

      {v
      m::S<Key = int, Value = char*>
      |    |
      |    bindings: two of them
      path
      v} *)
  module Mt_with : sig
    val path : mt_with -> path option
    val bindings : mt_with -> type_binding list
  end

  (** One `Key = int` of an {!Mt_with}.

      {v
      Key = int
      |     |
      name  ty
      v} *)
  module Type_binding : sig
    val name : type_binding -> Token.t option
    val ty : type_binding -> type_ option
  end

  (** A module type written in place, as the braces and what is in them in
      [module m : { type T; }]. *)
  module Mt_body : sig
    val decls : mt_body -> decl list
  end

  (** A module that is named: `a::b`. *)
  module Me_path : sig
    val path : me_path -> path option
  end

  (** A functor applied to modules.

      {v
      coll::map(word, m::n)
      |         |
      functor_  args: two paths
      v} *)
  module Me_apply : sig
    val functor_ : me_apply -> path option
    val args : me_apply -> path list
  end

  (** A choice between modules, made at compile time.

      {v
      module os = switch (target::os) {     condition: target::os
          case target::OS_LINUX: linux;     cases: the first
          default: other;                          the second
      };
      v} *)
  module Me_switch : sig
    val condition : me_switch -> expr option
    val cases : me_switch -> module_case list
  end

  (** One case of a {!Me_switch}.

      {v
      case target::OS_LINUX: linux;
      |                      |
      case                   module_expr
      v} *)
  module Module_case : sig
    val case : module_case -> case option
    val module_ : module_case -> module_expr option
  end
end

(** Types, and what can be read as a type or as an expression. *)
module type TYPE_VIEWS = sig
  (** A whole type: a specifier, the suffixes after it, and qualifiers around
      them.

      {v
      const char*[]
            |   |
            |   suffixes, which structure applies
            specifier
      v} *)
  module Type : sig
    val specifier : type_ -> specifier option
    (** [specifier t] is what the type starts with, under its qualifiers. It is
        a [Spec_error] only if there is no other. *)

    val structure : type_ -> ty option
    (** [structure t] is what the type is, as {!ty} shows. For `const char*[]`
        it is a slice of pointers to `const char`. It is [None] if the type has
        no specifier, as where a type is missing. *)

    val enumerators : type_ -> enumerator list
    (** [enumerators t] is those of every `enum` body in the type, whose names
        are declared where the type is. In this program they are `ON` and `OFF`,
        so that `OFF` is a name in the whole file:

        {v
        type Lamp = struct {
            enum { ON, OFF } state;
        };

        bool is_off(Lamp lamp) {
            return lamp.state == OFF;
        }
        v}

        The result of a function type is looked into, as in
        [type F = enum { A, B }(int);]. An `enum` body in a parameter, a type
        argument or a `typeof` is not among them. *)
  end

  (** A type made of keywords. `unsigned long long` has three. *)
  module Ty_basic : sig
    val keywords : ty_basic -> Token.t list
  end

  (** A name with the modules it is in. The segments of `coll::map::Key` are
      `coll`, `map` and `Key`. *)
  module Path : sig
    val segments : path -> Token.t list
  end

  (** A type that is named, perhaps with type arguments.

      {v
      coll::Pair<int, char*>
      |          |
      path       args: two of them
      v} *)
  module Ty_name : sig
    val path : ty_name -> path option

    val args : ty_name -> type_arg list
    (** [args t] is empty if there are none. *)
  end

  (** A `struct` or a `union` written with its body. It has no name of its own.

      {v
      struct { int x, y; float z; }
      |        |
      kind     members: two items
      v} *)
  module Ty_struct : sig
    val kind : ty_struct -> struct_kind option
    val members : ty_struct -> member_item list
  end

  (** One declaration in the body of a `struct`, a `union` or an `enum union`.

      {v
      [[a]] alignas(8) int x, y;
      |     |          |   |
      |     alignas    ty  declarators: x and y
      attributes
      v} *)
  module Member : sig
    val attributes : member -> attr_spec list
    val alignas : member -> alignas list
    val ty : member -> type_ option

    val declarators : member -> member_declarator list
    (** [declarators member] is empty for an anonymous `struct` or `union`
        member, as in [union { int i; float f; };]. *)
  end

  (** A name in a {!Member}, with a width if it is a bit-field.

      {v
      flags : 3
      |       |
      name    width
      v} *)
  module Member_declarator : sig
    val name : member_declarator -> Token.t option
    (** [name declarator] is [None] for an unnamed bit-field, as in `int : 3;`.
    *)

    val width : member_declarator -> expr option
    (** [width declarator] is [None] if the member is not a bit-field. *)
  end

  (** An `enum` written with its body.

      {v
      enum : unsigned char { RED, GREEN = 3 }
             |               |
             underlying      enumerators
      v} *)
  module Ty_enum : sig
    val underlying : ty_enum -> type_ option
    (** [underlying t] is [None] if it was left out. *)

    val enumerators : ty_enum -> enumerator list
  end

  (** One of the names of a {!Ty_enum}.

      {v
      GREEN [[deprecated]] = 3
      |     |                |
      name  attributes       value
      v} *)
  module Enumerator : sig
    val name : enumerator -> Token.t option
    val attributes : enumerator -> attr_spec list

    val value : enumerator -> expr option
    (** [value enumerator] is [None] if it was left out. *)
  end

  (** An `enum union`: one of several cases, and which one it is.

      {v
      enum union : int { float circle; int square; }
                   |     |
                   |     members: the cases
                   underlying
      v} *)
  module Ty_enum_union : sig
    val underlying : ty_enum_union -> type_ option
    (** [underlying t] is [None] if it was left out. *)

    val members : ty_enum_union -> member_item list
  end

  (** A type that a C header declares with a tag.

      {v
      struct c::stat
      |      |
      kind   path
      v} *)
  module Ty_tag : sig
    val kind : ty_tag -> tag_kind option
    val path : ty_tag -> path option
  end

  (** The type of an expression, or of another type.

      {v
      typeof(x + 1)
      |      |
      kind   operand
      v} *)
  module Ty_typeof : sig
    val kind : ty_typeof -> typeof_kind option
    val operand : ty_typeof -> operand option
  end

  (** The `[4]` of `int[4]`. *)
  module Array_suffix : sig
    val bracket : array_suffix -> bracket
  end

  (** The `(char*, int)` of the function type `void(char*, int)`. *)
  module Fn_suffix : sig
    val params : fn_suffix -> param list

    val variadic : fn_suffix -> Token.t option
    (** [variadic suffix] is the `...` of `int(char* format, ...)`. *)
  end

  (** What is a type if its names are types, and an expression if they are
      values. The parser does not know which, so the node has a neutral form, a
      path and groups, and both readings can be asked for:

      {v
      sizeof(f(x)[3])

      path     f
      groups   (x), then [3]

      as_type                    as_expr
      -------------------------  -------------------------
      Either_array, length 3     Expr_index, index 3
        Either_function, of x      Expr_call, with x
          Either_name f              Expr_path f
      v}

      The first is an array of 3 functions that take an `x` and return an `f`.
      The second calls `f` with `x` and indexes the result. Name resolution says
      what `f` is, and with that which one is meant. *)
  module Type_or_expr : sig
    val path : type_or_expr -> path option

    val groups : type_or_expr -> neutral_group list
    (** [groups e] is in source order. *)

    val as_type : type_or_expr -> either_type option
    (** [as_type e] is [e] read as a type. It is [None] when the path is
        missing. *)

    val as_expr : type_or_expr -> expr option
    (** [as_expr e] is [e] read as an expression: what the parser gives where
        only an expression can be. It is [None] when the path is missing. Its
        nodes are in a tree of their own, with the tokens of this one, so their
        parents do not lead back to the file. *)
  end

  (** The `[3]` of `f(x)[3]`: the length of an array, or an index. *)
  module Neutral_index : sig
    val expr : neutral_index -> expr option
  end

  (** The `(x, y)` of `f(x, y)`: the types of parameters, or arguments. *)
  module Neutral_args : sig
    val args : neutral_args -> type_or_expr list
  end
end

(** Statements. *)
module type STMT_VIEWS = sig
  (** Statements in braces.

      {v
      [[a]] { int x = 1; f(x); }
      |       |
      |       stmts: two of them
      attributes
      v} *)
  module Block : sig
    val attributes : block -> attr_spec list
    val stmts : block -> stmt list
  end

  (** `return e;` or `return;`. *)
  module Return_stmt : sig
    val value : return_stmt -> expr option
    (** [value s] is [None] for `return;`. *)
  end

  (** An expression and a `;`, as a call. A macro invocation that expands to a
      statement is one of these too, such as `#warning "todo";`. *)
  module Expr_stmt : sig
    val expr : expr_stmt -> expr option
  end

  (** An assignment. It is a statement and not an expression, but it can also be
      in a list of a `for`.

      {v
      total += x;
      |     |  |
      |     |  value
      |     op
      target
      v} *)
  module Assign_stmt : sig
    val target : assign_stmt -> expr option
    val op : assign_stmt -> assign_op option
    val value : assign_stmt -> expr option
  end

  (** What is in the parentheses after `if`, `switch` and `while`, also that of
      a `do`. A variable can be declared there, and there are three forms:

      {v
      if (n > 0)
          |
          condition

      if (int n = f(); n > 0)
          |            |
          declaration  condition

      if (int*? p = g())
          |
          declaration, with no condition
      v} *)
  module Cond_header : sig
    val declaration : cond_header -> decl option
    (** [declaration header] is [None] if no variable is declared. *)

    val condition : cond_header -> expr option
    (** [condition header] is [None] when the declared variable is the
        condition. In `if ()` it is an [Expr_error]. *)
  end

  (** A choice between two statements.

      {v
      if (x) f(); else g();
         |   |         |
         |   then_     else_
         header
      v} *)
  module If_stmt : sig
    val header : if_stmt -> cond_header option

    val then_ : if_stmt -> stmt option
    (** [then_ s] is what follows the parentheses. In `if (x) else g();`, which
        is an error, it is a [Stmt_error]. *)

    val else_ : if_stmt -> stmt option
    (** [else_ s] is [None] without an `else`. For `else if` it is another
        [Stmt_if]. *)
  end

  (** A choice between cases, each of which starts with its labels:

      {v
      switch (n) {        header: (n)
          case 0:         clause 1, labels 0 and 1
          case 1:
              f();                  body: two statements
              break;
          default:        clause 2, label default
              g();                  body: one statement
      }
      v} *)
  module Switch_stmt : sig
    val header : switch_stmt -> cond_header option
    val clauses : switch_stmt -> case_clause list
  end

  (** Labels, and the statements up to the next label. *)
  module Case_clause : sig
    val labels : case_clause -> case_label list
    (** [labels clause] is one or more, which share the body. *)

    val body : case_clause -> stmt list
  end

  (** One `case` or `default`, up to its colon.

      {v
      [[a]] case .circle(r):
      |          |
      |          label
      attributes
      v} *)
  module Case_label : sig
    val attributes : case_label -> attr_spec list
    val label : case_label -> label option
  end

  (** A case of an `enum union`, and a name for what it holds.

      {v
      .circle(r)
       | |
       | binding
       name
      v} *)
  module Case_pattern : sig
    val name : case_pattern -> Token.t option

    val binding : case_pattern -> binding option
    (** [binding pattern] is [None] for `.circle`, which binds nothing. *)
  end

  (** A loop that checks its condition first.

      {v
      while (n > 0) n--;
            |       |
            header  body
      v} *)
  module While_stmt : sig
    val header : while_stmt -> cond_header option
    val body : while_stmt -> stmt option
  end

  (** A loop that checks its condition last.

      {v
      do n--; while (n > 0);
         |          |
         body       header
      v} *)
  module Do_stmt : sig
    val body : do_stmt -> stmt option
    val header : do_stmt -> cond_header option
  end

  (** C's `for`. Each of the three clauses can be empty.

      {v
      for (int i = 0, j = 9; i < j; i++, j--) f();
           |                 |      |         |
           init              |      |         body
                             |      step: two items
                             condition
      v} *)
  module For_stmt : sig
    val init : for_stmt -> for_init option
    (** [init s] is [Some For_nothing] for `for (; i < n;)`. It is [None] only
        if there is nothing to read after `for`, and then the condition is
        [None] and the step empty as well. *)

    val condition : for_stmt -> expr option
    (** [condition s] is [None] if it was left out. *)

    val step : for_stmt -> for_item list
    (** [step s] is empty if it was left out. *)

    val body : for_stmt -> stmt option
  end

  (** [loop { ... }], which repeats until something leaves it. *)
  module Loop_stmt : sig
    val body : loop_stmt -> block option
    (** [body s] is [None] only if there are no braces, which is an error. *)
  end

  (** `break;` or `break outer;`. *)
  module Break_stmt : sig
    val label : break_stmt -> Token.t option
    (** [label s] is the `outer` of `break outer;`, and [None] for `break;`. *)
  end

  (** `continue;` or `continue outer;`. *)
  module Continue_stmt : sig
    val label : continue_stmt -> Token.t option
    (** [label s] is the `outer` of `continue outer;`, and [None] for
        `continue;`. *)
  end

  (** A statement that runs when the block is left.

      {v
      defer close(file);
            |
            body
      v} *)
  module Defer_stmt : sig
    val body : defer_stmt -> stmt option
  end

  (** A loop or a `switch` with a name for `break` and `continue`.

      {v
      outer: while (true) f();
      |      |
      label  body
      v} *)
  module Labeled_stmt : sig
    val label : labeled_stmt -> Token.t option
    val body : labeled_stmt -> stmt option
  end
end

(** Expressions. *)
module type EXPR_VIEWS = sig
  (** A number, a character, a string, or a keyword such as `true`. *)
  module Expr_lit : sig
    val tokens : expr_lit -> Token.t list
    (** [tokens e] is one token, or several adjacent string literals, as in `"a"
        "b"`. *)
  end

  (** A name, perhaps with type arguments.

      {v
      coll::find::<int, auto>(xs)
      |            |
      path         type_args: two of them
      v} *)
  module Expr_path : sig
    val path : expr_path -> path option

    val type_args : expr_path -> type_arg list option
    (** [type_args e] is [None] when there is no `::<`. *)
  end

  (** An expression in parentheses. *)
  module Expr_paren : sig
    val inner : expr_paren -> expr option

    val as_type_or_expr : expr_paren -> type_or_expr option
    (** [as_type_or_expr e] is what `(T)` is if `T` names a type, as in the cast
        `(T)(x)`, which has the tree of a call. It is [None] if there is more
        than a path in the parentheses. The result is a node of its own, outside
        the tree of the file. *)
  end

  (** An operator and what is after it.

      {v
      -x
      ||
      |operand
      op
      v} *)
  module Expr_prefix : sig
    val op : expr_prefix -> prefix_op option
    val operand : expr_prefix -> expr option
  end

  (** An operator and what is before it.

      {v
      x++
      ||
      |op
      operand
      v} *)
  module Expr_postfix : sig
    val op : expr_postfix -> postfix_op option
    val operand : expr_postfix -> expr option
  end

  (** An operator between two expressions.

      {v
      a + b
      | | |
      | | rhs
      | op
      lhs
      v} *)
  module Expr_binary : sig
    val lhs : expr_binary -> expr option

    val op : expr_binary -> binary_op option
    (** [op e] is one operator also where the lexer gives several tokens: `>>`
        is two `>`, as in `Vec<Vec<int>>`, and `>=` is `>` and `=`. *)

    val rhs : expr_binary -> expr option
  end

  (** A choice between two values.

      {v
      a ? b : c
      |   |   |
      |   |   else_
      |   then_
      condition
      v} *)
  module Expr_cond : sig
    val condition : expr_cond -> expr option
    val then_ : expr_cond -> expr option
    val else_ : expr_cond -> expr option
  end

  (** A call.

      {v
      f(a, b)
      | |
      | args: two of them
      callee
      v} *)
  module Expr_call : sig
    val callee : expr_call -> expr option
    val args : expr_call -> expr list
  end

  (** One element.

      {v
      xs[i]
      |  |
      |  index
      base
      v} *)
  module Expr_index : sig
    val base : expr_index -> expr option
    val index : expr_index -> expr option
  end

  (** A member of a value, or of what a pointer points to: `p.x` is also what C
      writes as `p->x`.

      {v
      p.x
      | |
      | name
      base
      v} *)
  module Expr_member : sig
    val base : expr_member -> expr option
    val name : expr_member -> Token.t option
  end

  (** A part of an array or of a slice.

      {v
      xs[a..b]
      |  |  |
      |  |  high
      |  low
      base
      v} *)
  module Expr_slice : sig
    val base : expr_slice -> expr option

    val low : expr_slice -> expr option
    (** [low e] is [None] in `xs[..b]`. *)

    val high : expr_slice -> expr option
    (** [high e] is [None] in `xs[a..]`. *)
  end

  (** The size of a type, or of the type of an expression. *)
  module Expr_sizeof : sig
    val operand : expr_sizeof -> operand option
    (** [operand e] is an expression for `sizeof e` and `sizeof (x)[0]`. For
        `sizeof(x)` it is an [Operand_type_or_expr]. *)
  end

  (** The alignment of a type: `alignof(int)`. *)
  module Expr_alignof : sig
    val operand : expr_alignof -> operand option
  end

  (** A compound literal, a value of a type that is named in front of it.

      {v
      (Point){ 1, 2 }
       |     |
       ty    initializer_
      v} *)
  module Expr_compound : sig
    val ty : expr_compound -> operand option
    (** [ty e] is an [Operand_type], or an [Operand_type_or_expr] for [(T){ 1 }]
        and [(T[2]){ 1, 2 }]. Only a type is meaningful here. But the parser
        cannot tell which a name is, so this returns the tree as it is, and name
        resolution rejects an operand that is not a type. *)

    val initializer_ : expr_compound -> expr_braced option
  end

  (** A conversion to a type.

      {v
      (int)x
       |   |
       ty  operand
      v}

      `(T)(x)` is not one of these but a call, as the parser cannot tell the two
      apart. See {!Expr_paren.as_type_or_expr}. *)
  module Expr_cast : sig
    val ty : expr_cast -> operand option
    (** [ty e] is an [Operand_type], or an [Operand_type_or_expr] if the type
        can also be read as an expression, as in `(T)x`. Name resolution rejects
        an operand that is not a type. *)

    val operand : expr_cast -> expr option
  end

  (** A macro invocation. The arguments have one of three forms, see
      {!macro_arguments}.

      {v
      #to_enum(Color, n)
      |        |
      name     arguments: two operands
      v} *)
  module Expr_macro : sig
    val name : expr_macro -> Token.t option
    (** [name e] is the `#to_enum` token. *)

    val arguments : expr_macro -> macro_arguments
  end

  (** Values in braces: [{ 1, 2 }]. *)
  module Expr_braced : sig
    val items : expr_braced -> init_item list
  end

  (** One value of an {!Expr_braced}, perhaps with where it goes.

      {v
      { .corners[0].x = 1, 2 }
        |               |
        |               value
        designators: three of them
      v} *)
  module Init_item : sig
    val designators : init_item -> designator list
    (** [designators item] is empty for a value alone, as the `2` above. *)

    val value : init_item -> expr option
  end

  (** One step to a part of what is initialized: `.corners` or `[0]`. *)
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
