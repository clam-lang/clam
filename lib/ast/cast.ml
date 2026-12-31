module Node = Cst.Node
open Ast_intf.Types

let view = View.unsafe
let syntax n = (n : _ View.t :> Node.t)
let span n = Node.span (syntax n)
let text (t : Token.t) = Token.to_string t.kind

(* The tokens directly in the node are the operator, then perhaps others: the
   `;` of an assignment, or the `:` of `a ? b : c`. *)
let operator_span n =
  match Node.child_tokens (syntax n) with
  | { token; _ } :: _ -> Some token.span
  | [] -> None

let find_all f n =
  let rec go acc n =
    let acc = match f n with Some x -> x :: acc | None -> acc in
    Node.child_nodes n |> List.fold ~init:acc go
  in
  List.rev (go [] n)

let decl_syntax = function
  | Decl_type n -> syntax n
  | Decl_var n -> syntax n
  | Decl_fn n -> syntax n
  | Decl_static_assert n -> syntax n
  | Decl_macro n -> syntax n
  | Decl_attr n -> syntax n
  | Decl_module n -> syntax n
  | Decl_module_type n -> syntax n
  | Decl_using n -> syntax n
  | Decl_error n -> syntax n

let expr_syntax = function
  | Expr_lit n -> syntax n
  | Expr_path n -> syntax n
  | Expr_paren n -> syntax n
  | Expr_prefix n -> syntax n
  | Expr_postfix n -> syntax n
  | Expr_binary n -> syntax n
  | Expr_cond n -> syntax n
  | Expr_call n -> syntax n
  | Expr_index n -> syntax n
  | Expr_member n -> syntax n
  | Expr_slice n -> syntax n
  | Expr_sizeof n -> syntax n
  | Expr_alignof n -> syntax n
  | Expr_compound n -> syntax n
  | Expr_cast n -> syntax n
  | Expr_macro n -> syntax n
  | Expr_braced n -> syntax n
  | Expr_error n -> syntax n

let expr_span e = Node.span (expr_syntax e)

let module_expr_span = function
  | Me_path node -> span node
  | Me_macro node -> span node
  | Me_apply node -> span node
  | Me_switch node -> span node
  | Me_error node -> span node

let stmt_syntax = function
  | Stmt_decl d -> decl_syntax d
  | Stmt_block n -> syntax n
  | Stmt_return n -> syntax n
  | Stmt_expr n -> syntax n
  | Stmt_assign n -> syntax n
  | Stmt_empty n -> syntax n
  | Stmt_if n -> syntax n
  | Stmt_switch n -> syntax n
  | Stmt_while n -> syntax n
  | Stmt_do n -> syntax n
  | Stmt_for n -> syntax n
  | Stmt_loop n -> syntax n
  | Stmt_break n -> syntax n
  | Stmt_continue n -> syntax n
  | Stmt_defer n -> syntax n
  | Stmt_labeled n -> syntax n
  | Stmt_error n -> syntax n

(* Casts.

   Each goes through [category], which gives a view of a node for what the node
   is, whatever the caller is looking for:

     node                                stmt node
     VarDecl  --category-->  Decl d ---> Some (Stmt_decl d)
     IfStmt   --category-->  Stmt s ---> Some s
     EBinary  --category-->  Expr _ ---> None

   Every kind is classified there once, so a new kind is a compile error and not
   a silent [None] in some cast. The casts then name every category, so a new
   category is a compile error too. *)

(* What a node is. A [Part] belongs to one kind of node, such as a [ParamList]
   to a function, and is found by its kind with [of_kind]. *)
type category =
  | Error_tree of error
  | Decl of decl
  | Whole_type of type_
  | Specifier of specifier
  | Suffix of suffix
  | Expr of expr
  | Stmt of stmt
  | Either of type_or_expr
  | Module_type of module_type
  | Module_expr of module_expr
  | Part

let category (n : Node.t) =
  match Node.kind n with
  | Cst.ErrorTree -> Error_tree (view n)
  | Cst.TypeDef -> Decl (Decl_type (view n))
  | Cst.VarDecl -> Decl (Decl_var (view n))
  | Cst.FnDecl -> Decl (Decl_fn (view n))
  | Cst.StaticAssert -> Decl (Decl_static_assert (view n))
  | Cst.MacroDecl -> Decl (Decl_macro (view n))
  | Cst.AttrDecl -> Decl (Decl_attr (view n))
  | Cst.ModuleDecl -> Decl (Decl_module (view n))
  | Cst.ModuleTypeDecl -> Decl (Decl_module_type (view n))
  | Cst.UsingDecl -> Decl (Decl_using (view n))
  | Cst.MtPath -> Module_type (Mt_path (view n))
  | Cst.MtWith -> Module_type (Mt_with (view n))
  | Cst.MtBody -> Module_type (Mt_body (view n))
  | Cst.MePath -> Module_expr (Me_path (view n))
  | Cst.MeApply -> Module_expr (Me_apply (view n))
  | Cst.MeSwitch -> Module_expr (Me_switch (view n))
  | Cst.Type -> Whole_type (view n)
  | Cst.TyBasic -> Specifier (Spec_basic (view n))
  | Cst.TyName -> Specifier (Spec_name (view n))
  | Cst.TyStruct -> Specifier (Spec_struct (view n))
  | Cst.TyEnum -> Specifier (Spec_enum (view n))
  | Cst.TyEnumUnion -> Specifier (Spec_enum_union (view n))
  | Cst.TyTag -> Specifier (Spec_tag (view n))
  | Cst.TyTypeof -> Specifier (Spec_typeof (view n))
  | Cst.PointerSuffix -> Suffix (Suffix_pointer (view n))
  | Cst.OptionalSuffix -> Suffix (Suffix_optional (view n))
  | Cst.ArraySuffix -> Suffix (Suffix_array (view n))
  | Cst.FnSuffix -> Suffix (Suffix_fn (view n))
  | Cst.TypeOrExpr -> Either (view n)
  | Cst.Block -> Stmt (Stmt_block (view n))
  | Cst.ReturnStmt -> Stmt (Stmt_return (view n))
  | Cst.ExprStmt -> Stmt (Stmt_expr (view n))
  | Cst.AssignStmt -> Stmt (Stmt_assign (view n))
  | Cst.EmptyStmt -> Stmt (Stmt_empty (view n))
  | Cst.IfStmt -> Stmt (Stmt_if (view n))
  | Cst.SwitchStmt -> Stmt (Stmt_switch (view n))
  | Cst.WhileStmt -> Stmt (Stmt_while (view n))
  | Cst.DoStmt -> Stmt (Stmt_do (view n))
  | Cst.ForStmt -> Stmt (Stmt_for (view n))
  | Cst.LoopStmt -> Stmt (Stmt_loop (view n))
  | Cst.BreakStmt -> Stmt (Stmt_break (view n))
  | Cst.ContinueStmt -> Stmt (Stmt_continue (view n))
  | Cst.DeferStmt -> Stmt (Stmt_defer (view n))
  | Cst.LabeledStmt -> Stmt (Stmt_labeled (view n))
  | Cst.ELit -> Expr (Expr_lit (view n))
  | Cst.EPath -> Expr (Expr_path (view n))
  | Cst.EParen -> Expr (Expr_paren (view n))
  | Cst.EPrefix -> Expr (Expr_prefix (view n))
  | Cst.EPostfix -> Expr (Expr_postfix (view n))
  | Cst.EBinary -> Expr (Expr_binary (view n))
  | Cst.ECond -> Expr (Expr_cond (view n))
  | Cst.ECall -> Expr (Expr_call (view n))
  | Cst.EIndex -> Expr (Expr_index (view n))
  | Cst.EMember -> Expr (Expr_member (view n))
  | Cst.ESlice -> Expr (Expr_slice (view n))
  | Cst.ESizeof -> Expr (Expr_sizeof (view n))
  | Cst.EAlignof -> Expr (Expr_alignof (view n))
  | Cst.ECompound -> Expr (Expr_compound (view n))
  | Cst.ECast -> Expr (Expr_cast (view n))
  | Cst.EMacro -> Expr (Expr_macro (view n))
  | Cst.EBraced -> Expr (Expr_braced (view n))
  | Cst.File | Cst.Variable | Cst.TypeParams | Cst.TypeParam | Cst.ParamList
  | Cst.Param | Cst.Variadic | Cst.AttrSpec | Cst.Attr | Cst.AttrArgs
  | Cst.Alignas | Cst.Path | Cst.TypeArgs | Cst.AutoArg | Cst.MemberList
  | Cst.Member | Cst.MemberDeclarator | Cst.EnumeratorList | Cst.Enumerator
  | Cst.ArgList | Cst.InitItem | Cst.Designator | Cst.NeutralIndex
  | Cst.NeutralArgs | Cst.MacroArgs | Cst.CondHeader | Cst.CaseClause
  | Cst.CaseLabel | Cst.CasePattern | Cst.ForHeader | Cst.ForList
  | Cst.ModuleBody | Cst.FunctorParams | Cst.FunctorParam | Cst.ModuleAscription
  | Cst.TypeBindings | Cst.TypeBinding | Cst.ModuleArgs | Cst.ModuleCase
  | Cst.UsingNames ->
      Part

let of_kind kind (n : Node.t) =
  if Node.kind n = kind then Some (view n) else None

let file = of_kind Cst.File
let type_ = of_kind Cst.Type
let path = of_kind Cst.Path

let decl n =
  match category n with
  | Error_tree e -> Some (Decl_error e)
  | Decl d -> Some d
  | Whole_type _ | Specifier _ | Suffix _ | Expr _ | Stmt _ | Either _
  | Module_type _ | Module_expr _ | Part ->
      None

let module_type n =
  match category n with
  | Error_tree e -> Some (Mt_error e)
  | Module_type t -> Some t
  | Decl _ | Whole_type _ | Specifier _ | Suffix _ | Expr _ | Stmt _ | Either _
  | Module_expr _ | Part ->
      None

let module_expr n =
  match category n with
  | Error_tree e -> Some (Me_error e)
  | Module_expr e -> Some e
  | Expr (Expr_macro m) -> Some (Me_macro m)
  | Expr
      ( Expr_lit _ | Expr_path _ | Expr_paren _ | Expr_prefix _ | Expr_postfix _
      | Expr_binary _ | Expr_cond _ | Expr_call _ | Expr_index _ | Expr_member _
      | Expr_slice _ | Expr_sizeof _ | Expr_alignof _ | Expr_compound _
      | Expr_cast _ | Expr_braced _ | Expr_error _ )
  | Decl _ | Whole_type _ | Specifier _ | Suffix _ | Stmt _ | Either _
  | Module_type _ | Part ->
      None

let specifier n =
  match category n with
  | Error_tree e -> Some (Spec_error e)
  | Specifier s -> Some s
  | Decl _ | Whole_type _ | Suffix _ | Expr _ | Stmt _ | Either _
  | Module_type _ | Module_expr _ | Part ->
      None

let suffix n =
  match category n with
  | Suffix s -> Some s
  | Error_tree _ | Decl _ | Whole_type _ | Specifier _ | Expr _ | Stmt _
  | Either _ | Module_type _ | Module_expr _ | Part ->
      None

let expr n =
  match category n with
  | Error_tree e -> Some (Expr_error e)
  | Expr e -> Some e
  | Decl _ | Whole_type _ | Specifier _ | Suffix _ | Stmt _ | Either _
  | Module_type _ | Module_expr _ | Part ->
      None

let stmt n =
  match category n with
  | Error_tree e -> Some (Stmt_error e)
  | Decl d -> Some (Stmt_decl d)
  | Stmt s -> Some s
  | Whole_type _ | Specifier _ | Suffix _ | Expr _ | Either _ | Module_type _
  | Module_expr _ | Part ->
      None

(* In a node that can hold a declaration and an expression, an error tree could
   be either, so it is not taken for the declaration. *)
let decl_written n =
  match category n with
  | Decl d -> Some d
  | Error_tree _ | Whole_type _ | Specifier _ | Suffix _ | Expr _ | Stmt _
  | Either _ | Module_type _ | Module_expr _ | Part ->
      None

let operand n =
  match category n with
  | Error_tree e -> Some (Operand_expr (Expr_error e))
  | Whole_type t -> Some (Operand_type t)
  | Expr e -> Some (Operand_expr e)
  | Either e -> Some (Operand_type_or_expr e)
  | Decl _ | Specifier _ | Suffix _ | Stmt _ | Module_type _ | Module_expr _
  | Part ->
      None

let member_item n =
  match category n with
  | Error_tree e -> Some (Member_error e)
  | Decl (Decl_static_assert s) -> Some (Member_static_assert s)
  | Part -> of_kind Cst.Member n |> Option.map (fun m -> Member_declaration m)
  | Decl
      ( Decl_type _ | Decl_var _ | Decl_fn _ | Decl_macro _ | Decl_attr _
      | Decl_module _ | Decl_module_type _ | Decl_using _ | Decl_error _ )
  | Whole_type _ | Specifier _ | Suffix _ | Expr _ | Stmt _ | Either _
  | Module_type _ | Module_expr _ ->
      None

let stmt_attributes s =
  stmt_syntax s |> Node.child_nodes |> List.filter_map (of_kind Cst.AttrSpec)
