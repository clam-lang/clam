module Node = Cst.Node
include Ast_intf.Types

let view = View.unsafe
let syntax n = (n : _ View.t :> Node.t)
let span n = Node.span (syntax n)
let text (t : Token.t) = Token.to_string t.kind

let find_all f n =
  let rec go acc n =
    let acc = match f n with Some x -> x :: acc | None -> acc in
    List.fold_left go acc (Node.child_nodes n)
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
  | Decl_error n -> syntax n

let module_type_syntax = function
  | Mt_path n -> syntax n
  | Mt_with n -> syntax n
  | Mt_body n -> syntax n
  | Mt_error n -> syntax n

let module_expr_syntax = function
  | Me_path n -> syntax n
  | Me_macro n -> syntax n
  | Me_apply n -> syntax n
  | Me_switch n -> syntax n
  | Me_error n -> syntax n

let specifier_syntax = function
  | Spec_basic n -> syntax n
  | Spec_name n -> syntax n
  | Spec_struct n -> syntax n
  | Spec_enum n -> syntax n
  | Spec_enum_union n -> syntax n
  | Spec_tag n -> syntax n
  | Spec_typeof n -> syntax n
  | Spec_error n -> syntax n

let expr_syntax = function
  | Expr_lit n -> syntax n
  | Expr_path n -> syntax n
  | Expr_paren n -> syntax n
  | Expr_prefix n -> syntax n
  | Expr_postfix n -> syntax n
  | Expr_binary n -> syntax n
  | Expr_assign n -> syntax n
  | Expr_cond n -> syntax n
  | Expr_call n -> syntax n
  | Expr_index n -> syntax n
  | Expr_field n -> syntax n
  | Expr_slice n -> syntax n
  | Expr_sizeof n -> syntax n
  | Expr_alignof n -> syntax n
  | Expr_compound n -> syntax n
  | Expr_macro n -> syntax n
  | Expr_braced n -> syntax n
  | Expr_error n -> syntax n

let stmt_syntax = function
  | Stmt_decl d -> decl_syntax d
  | Stmt_block n -> syntax n
  | Stmt_return n -> syntax n
  | Stmt_expr n -> syntax n
  | Stmt_empty n -> syntax n
  | Stmt_if n -> syntax n
  | Stmt_switch n -> syntax n
  | Stmt_while n -> syntax n
  | Stmt_do n -> syntax n
  | Stmt_for n -> syntax n
  | Stmt_break n -> syntax n
  | Stmt_continue n -> syntax n
  | Stmt_defer n -> syntax n
  | Stmt_fallthrough n -> syntax n
  | Stmt_labeled n -> syntax n
  | Stmt_error n -> syntax n

(* Casts. Every CST kind is classified once, so a new kind is a compile error
   here rather than a silent [None] in some cast. *)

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
  | Cst.EmptyStmt -> Stmt (Stmt_empty (view n))
  | Cst.IfStmt -> Stmt (Stmt_if (view n))
  | Cst.SwitchStmt -> Stmt (Stmt_switch (view n))
  | Cst.WhileStmt -> Stmt (Stmt_while (view n))
  | Cst.DoStmt -> Stmt (Stmt_do (view n))
  | Cst.ForStmt -> Stmt (Stmt_for (view n))
  | Cst.BreakStmt -> Stmt (Stmt_break (view n))
  | Cst.ContinueStmt -> Stmt (Stmt_continue (view n))
  | Cst.DeferStmt -> Stmt (Stmt_defer (view n))
  | Cst.FallthroughStmt -> Stmt (Stmt_fallthrough (view n))
  | Cst.LabeledStmt -> Stmt (Stmt_labeled (view n))
  | Cst.ELit -> Expr (Expr_lit (view n))
  | Cst.EPath -> Expr (Expr_path (view n))
  | Cst.EParen -> Expr (Expr_paren (view n))
  | Cst.EPrefix -> Expr (Expr_prefix (view n))
  | Cst.EPostfix -> Expr (Expr_postfix (view n))
  | Cst.EBinary -> Expr (Expr_binary (view n))
  | Cst.EAssign -> Expr (Expr_assign (view n))
  | Cst.ECond -> Expr (Expr_cond (view n))
  | Cst.ECall -> Expr (Expr_call (view n))
  | Cst.EIndex -> Expr (Expr_index (view n))
  | Cst.EField -> Expr (Expr_field (view n))
  | Cst.ESlice -> Expr (Expr_slice (view n))
  | Cst.ESizeof -> Expr (Expr_sizeof (view n))
  | Cst.EAlignof -> Expr (Expr_alignof (view n))
  | Cst.ECompound -> Expr (Expr_compound (view n))
  | Cst.EMacro -> Expr (Expr_macro (view n))
  | Cst.EBraced -> Expr (Expr_braced (view n))
  | Cst.File | Cst.Variable | Cst.TypeParams | Cst.TypeParam | Cst.ParamList
  | Cst.Param | Cst.Variadic | Cst.AttrSpec | Cst.Attr | Cst.AttrArgs
  | Cst.Alignas | Cst.Path | Cst.TypeArgs | Cst.AutoArg | Cst.MemberList
  | Cst.Member | Cst.Field | Cst.EnumeratorList | Cst.Enumerator | Cst.ArgList
  | Cst.InitItem | Cst.Designator | Cst.NeutralIndex | Cst.NeutralArgs
  | Cst.MacroArgs | Cst.CondHeader | Cst.CaseClause | Cst.CaseLabel
  | Cst.ForHeader | Cst.ModuleBody | Cst.FunctorParams | Cst.FunctorParam
  | Cst.ModuleAscription | Cst.TypeBindings | Cst.TypeBinding | Cst.ModuleArgs
  | Cst.ModuleCase ->
      Part

let of_kind kind (n : Node.t) =
  if Node.kind n = kind then Some (view n) else None

let file = of_kind Cst.File
let type_ = of_kind Cst.Type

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
      | Expr_binary _ | Expr_assign _ | Expr_cond _ | Expr_call _ | Expr_index _
      | Expr_field _ | Expr_slice _ | Expr_sizeof _ | Expr_alignof _
      | Expr_compound _ | Expr_braced _ | Expr_error _ )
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

(* A declaration or an expression that is not an error: where a node holds
   both, an error tree is neither's. *)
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
  | Either e -> Some (Operand_either e)
  | Decl _ | Specifier _ | Suffix _ | Stmt _ | Module_type _ | Module_expr _
  | Part ->
      None

let member_item n =
  match (category n, Node.kind n) with
  | Error_tree e, _ -> Some (Member_error e)
  | Decl (Decl_static_assert s), _ -> Some (Member_static_assert s)
  | Part, Cst.Member -> Some (Member_fields (view n))
  | ( ( Decl _ | Whole_type _ | Specifier _ | Suffix _ | Expr _ | Stmt _
      | Either _ | Module_type _ | Module_expr _ | Part ),
      _ ) ->
      None

(* Children. Slots are found by kind, and by the tokens around them, so a
   missing piece gives [None] instead of shifting its neighbours. *)

let is_tok ks = function
  | Node.Token t -> List.mem t.token.kind ks
  | Node.Node _ -> false

let rec drop_through ks = function
  | [] -> []
  | c :: rest -> if is_tok ks c then rest else drop_through ks rest

let trees cs =
  List.filter_map (function Node.Node t -> Some t | Node.Token _ -> None) cs

let first cast cs = List.find_map cast (trees cs)
let kids n = Node.children (syntax n)
let all_kids cast n = List.filter_map cast (Node.child_nodes (syntax n))
let first_kid cast n = Node.find_child_node cast (syntax n)

let kid_tokens pred n =
  List.filter_map
    (fun (t : Node.token) -> if pred t.token.kind then Some t.token else None)
    (Node.tokens (syntax n))

let kid_token pred n =
  List.find_map
    (fun (t : Node.token) -> if pred t.token.kind then Some t.token else None)
    (Node.tokens (syntax n))

let rec take_until ks = function
  | [] -> []
  | c :: rest -> if is_tok ks c then [] else c :: take_until ks rest

let after ks n = drop_through ks (kids n)
let is_ident = function Token.Ident _ -> true | _ -> false
let ident n = kid_token is_ident n
let child kind n = first_kid (of_kind kind) n
let children kind n = all_kids (of_kind kind) n
let attributes n = children Cst.AttrSpec n
let nth_expr i n = List.nth_opt (all_kids expr n) i

let stmt_attributes s =
  List.filter_map (of_kind Cst.AttrSpec) (Node.child_nodes (stmt_syntax s))

let keyword_class k =
  match Token.classify k with
  | Keyword_token keyword -> Some keyword
  | Name_token | Constant_token | Macro_token | Punctuator_token | End_token ->
      None

let is_qualifier k = keyword_class k = Some Token.Type_qualifier

(* The keywords of a declaration before its type. *)
let is_specifier k = keyword_class k = Some Token.Storage_specifier

let type_arg c =
  match type_ c with
  | Some t -> Some (Arg_type t)
  | None ->
      Option.bind (of_kind Cst.AutoArg c) (fun auto ->
          Option.map (fun t -> Arg_auto t) (kid_token (fun _ -> true) auto))

let type_args n = all_kids type_arg n

let type_params n =
  match child Cst.TypeParams n with
  | Some ps -> children Cst.TypeParam ps
  | None -> []

let variadic n =
  Option.bind (child Cst.Variadic n) (fun v -> kid_token (fun _ -> true) v)

module File = struct
  let decls n = all_kids decl n
end

module Attr_spec = struct
  let attrs = children Cst.Attr
end

module Attr = struct
  let words n = kid_tokens (fun k -> k <> Token.ColonColon) n
  let prefixed n = Option.is_some (kid_token (fun k -> k = Token.ColonColon) n)

  let prefix n =
    match (prefixed n, words n) with
    | true, prefix :: _ -> Some prefix
    | true, [] | false, _ -> None

  let name n =
    match (prefixed n, words n) with
    | true, [ _; name ] | false, [ name ] -> Some name
    | (true | false), _ -> None

  let arguments n =
    Option.map
      (fun args ->
        let rec inner = function
          | [] | [ _ ] -> []
          | t :: rest -> t :: inner rest
        in
        let rec tokens (g : Cst.t) =
          List.concat_map
            (function Cst.Token t -> [ t ] | Cst.Tree t -> tokens t)
            g.children
        in
        match tokens (syntax args).green with
        | [] -> []
        | _ :: rest -> inner rest)
      (child Cst.AttrArgs n)
end

module Attr_decl = struct
  let attributes = attributes
end

module Alignas = struct
  let operand n = first_kid operand n
end

module Type_param = struct
  let name = ident
end

module Type_def = struct
  let attributes = attributes
  let name = ident
  let type_params = type_params
  let ty n = child Cst.Type n
end

module Variable = struct
  let name = ident
  let initializer_ n = first expr (after [ Token.Eq ] n)
end

module Var_decl = struct
  let attributes = attributes
  let specifiers n = kid_tokens is_specifier n
  let alignas = children Cst.Alignas
  let ty n = child Cst.Type n
  let variables = children Cst.Variable
end

module Param = struct
  let attributes = attributes
  let ty n = child Cst.Type n
  let name = ident
end

module Fn_decl = struct
  let attributes = attributes
  let specifiers n = kid_tokens is_specifier n
  let alignas = children Cst.Alignas
  let result n = child Cst.Type n
  let name = ident
  let type_params = type_params

  let params n =
    Option.fold ~none:[] ~some:(children Cst.Param) (child Cst.ParamList n)

  let variadic n = Option.bind (child Cst.ParamList n) variadic
  let body n = child Cst.Block n
end

module Static_assert = struct
  let condition n = first_kid expr n
  let message n = kid_token (function Token.String _ -> true | _ -> false) n
end

module Ty_basic = struct
  let keywords n = kid_tokens (fun _ -> true) n
end

module Path = struct
  let segments n = kid_tokens is_ident n
end

module Ty_name = struct
  let path n = child Cst.Path n
  let args n = Option.fold ~none:[] ~some:type_args (child Cst.TypeArgs n)
end

let members n =
  Option.fold ~none:[] ~some:(all_kids member_item) (child Cst.MemberList n)

module Ty_struct = struct
  let kind n =
    List.find_map
      (fun (t : Node.token) ->
        match t.token.kind with
        | Token.Struct -> Some Struct
        | Token.Union -> Some Union
        | _ -> None)
      (Node.tokens (syntax n))

  let members = members
end

module Field = struct
  let name = ident
  let width n = first expr (after [ Token.Colon ] n)
end

module Member = struct
  let attributes = attributes
  let alignas = children Cst.Alignas
  let ty n = child Cst.Type n
  let fields = children Cst.Field
end

module Enumerator = struct
  let name = ident
  let attributes = attributes
  let value n = first expr (after [ Token.Eq ] n)
end

module Ty_enum = struct
  let underlying n = child Cst.Type n

  let enumerators n =
    Option.fold ~none:[] ~some:(children Cst.Enumerator)
      (child Cst.EnumeratorList n)
end

module Ty_enum_union = struct
  let underlying n = child Cst.Type n
  let members = members
end

module Ty_tag = struct
  let kind n =
    List.find_map
      (fun (t : Node.token) ->
        match t.token.kind with
        | Token.Struct -> Some Tag_struct
        | Token.Union -> Some Tag_union
        | Token.Enum -> Some Tag_enum
        | _ -> None)
      (Node.tokens (syntax n))

  let path n = child Cst.Path n
end

module Ty_typeof = struct
  let kind n =
    List.find_map
      (fun (t : Node.token) ->
        match t.token.kind with
        | Token.Typeof -> Some Typeof
        | Token.Typeof_unqual -> Some Typeof_unqual
        | _ -> None)
      (Node.tokens (syntax n))

  let operand n = first_kid operand n
end

module Array_suffix = struct
  let bracket n =
    match (first_kid expr n, kid_token (fun k -> k = Token.Star) n) with
    | Some length, _ -> Fixed length
    | None, Some _ -> Inferred
    | None, None -> Slice
end

module Fn_suffix = struct
  let params = children Cst.Param
  let variadic = variadic
end

module Neutral_index = struct
  let expr n = first_kid expr n
end

module Neutral_args = struct
  let args = children Cst.TypeOrExpr
end

module Type_or_expr = struct
  let path n = child Cst.Path n

  let group c =
    match of_kind Cst.NeutralIndex c with
    | Some index -> Some (Group_index index)
    | None ->
        Option.map (fun args -> Group_args args) (of_kind Cst.NeutralArgs c)

  let groups n = all_kids group n

  (* A run of adjacent brackets, and the groups after it. *)
  let rec index_run = function
    | Group_index i :: rest ->
        let run, rest = index_run rest in
        (i :: run, rest)
    | (Group_args _ :: _ | []) as rest -> ([], rest)

  let rec as_type n =
    Option.map (fun p -> apply_type (Either_name p) (groups n)) (path n)

  (* As for a type's suffixes: left to right, a run of brackets in C order. *)
  and apply_type ty = function
    | [] -> ty
    | Group_index _ :: _ as groups ->
        let run, rest = index_run groups in
        let array i elem =
          Either_array { length = Neutral_index.expr i; elem }
        in
        apply_type (List.fold_right array run ty) rest
    | Group_args args :: rest ->
        let params = List.filter_map as_type (Neutral_args.args args) in
        apply_type (Either_function { result = ty; params }) rest

  let rec as_expr n =
    Option.map
      (fun p -> List.fold_left apply_expr (Either_path p) (groups n))
      (path n)

  and apply_expr e = function
    | Group_index i -> Either_index { base = e; index = Neutral_index.expr i }
    | Group_args args ->
        let args = List.filter_map as_expr (Neutral_args.args args) in
        Either_call { callee = e; args }
end

module Module_body = struct
  let decls n = all_kids decl n
end

module Functor_param = struct
  let name = ident
  let module_type n = first_kid module_type n
end

module Module_ascription = struct
  let module_type n = first_kid module_type n
end

module Module_decl = struct
  let attributes = attributes
  let name = ident

  let params n =
    Option.map (children Cst.FunctorParam) (child Cst.FunctorParams n)

  let ascription n = child Cst.ModuleAscription n
  let body n = child Cst.ModuleBody n
  let bound n = first module_expr (after [ Token.Eq ] n)

  let form n =
    match (params n, body n, bound n) with
    | None, Some body, _ -> Some (Module_with_body body)
    | Some params, Some body, _ -> Some (Functor_with_body { params; body })
    | (Some _ | None), None, Some e -> Some (Module_bound e)
    | Some params, None, None -> Some (Functor_declared params)
    | None, None, None -> None
end

module Module_type_decl = struct
  let attributes = attributes
  let name = ident
  let module_type n = first_kid module_type n
end

module Mt_path = struct
  let path n = child Cst.Path n
end

module Type_binding = struct
  let name = ident
  let ty n = child Cst.Type n
end

module Mt_with = struct
  let path n = child Cst.Path n

  let bindings n =
    Option.fold ~none:[] ~some:(children Cst.TypeBinding)
      (child Cst.TypeBindings n)
end

module Mt_body = struct
  let decls n = all_kids decl n
end

module Me_path = struct
  let path n = child Cst.Path n
end

module Me_apply = struct
  let functor_ n = child Cst.Path n

  let args n =
    Option.fold ~none:[] ~some:(children Cst.Path) (child Cst.ModuleArgs n)
end

module Type = struct
  let specifier n =
    let specifiers = all_kids specifier n in
    let written = function
      | Spec_error _ -> false
      | Spec_basic _ | Spec_name _ | Spec_struct _ | Spec_enum _
      | Spec_enum_union _ | Spec_tag _ | Spec_typeof _ ->
          true
    in
    match List.find_opt written specifiers with
    | Some _ as s -> s
    | None -> List.nth_opt specifiers 0

  let suffixes n = all_kids suffix n

  (* A suffix with the qualifiers written after it. *)
  type level = { suffix : suffix; qualifiers : Token.t list }

  let qualify qualifiers ty =
    match qualifiers with [] -> ty | _ :: _ -> Ty_qualified { qualifiers; ty }

  (* The qualifiers around the specifier, then each suffix with the
     qualifiers after it. *)
  let levels n =
    let add q levels =
      match levels with
      | [] -> []
      | l :: rest -> { l with qualifiers = l.qualifiers @ [ q ] } :: rest
    in
    let step (base, levels) = function
      | Node.Token (t : Node.token) when is_qualifier t.token.kind -> (
          match levels with
          | [] -> (base @ [ t.token ], [])
          | _ :: _ -> (base, add t.token levels))
      | Node.Token _ -> (base, levels)
      | Node.Node c -> (
          match suffix c with
          | Some suffix -> (base, { suffix; qualifiers = [] } :: levels)
          | None -> (base, levels))
    in
    let base, levels = List.fold_left step ([], []) (kids n) in
    (base, List.rev levels)

  let array (suffix : array_suffix) elem =
    match Array_suffix.bracket suffix with
    | Slice -> Ty_slice { suffix; elem }
    | Inferred -> Ty_array { suffix; length = Length_inferred; elem }
    | Fixed e -> Ty_array { suffix; length = Length e; elem }

  (* A run of adjacent bracket suffixes, which ends after one that has
     qualifiers, and the levels after it. *)
  type array_run = {
    arrays : array_suffix list;
    run_qualifiers : Token.t list;
    after : level list;
  }

  let rec array_run = function
    | { suffix = Suffix_array a; qualifiers = [] } :: rest ->
        let run = array_run rest in
        { run with arrays = a :: run.arrays }
    | { suffix = Suffix_array a; qualifiers = _ :: _ as run_qualifiers }
      :: after ->
        { arrays = [ a ]; run_qualifiers; after }
    | ( []
      | { suffix = Suffix_pointer _ | Suffix_optional _ | Suffix_fn _; _ } :: _
        ) as after ->
        { arrays = []; run_qualifiers = []; after }

  (* Suffixes apply left to right, except that a run of brackets is in C
     order: the first bracket of the run is the outermost array. *)
  let rec apply ty = function
    | [] -> ty
    | { suffix = Suffix_array _; _ } :: _ as levels ->
        let { arrays; run_qualifiers; after } = array_run levels in
        apply (qualify run_qualifiers (List.fold_right array arrays ty)) after
    | { suffix = Suffix_pointer suffix; qualifiers } :: rest ->
        apply (qualify qualifiers (Ty_pointer { suffix; pointee = ty })) rest
    | { suffix = Suffix_optional suffix; qualifiers } :: rest ->
        apply (qualify qualifiers (Ty_optional { suffix; inner = ty })) rest
    | { suffix = Suffix_fn suffix; qualifiers } :: rest ->
        apply (qualify qualifiers (Ty_function { suffix; result = ty })) rest

  let structure n =
    Option.map
      (fun s ->
        let base, levels = levels n in
        apply (qualify base (Ty_specifier s)) levels)
      (specifier n)
end

module Block = struct
  let attributes = attributes
  let stmts n = all_kids stmt n
end

module Return_stmt = struct
  let value n = first_kid expr n
end

module Expr_stmt = struct
  let expr n = first_kid expr n
end

module Cond_header = struct
  let declaration n = first_kid decl_written n
  let condition n = first_kid expr n
end

module If_stmt = struct
  let header n = child Cst.CondHeader n
  let then_ n = first stmt (take_until [ Token.Else ] (kids n))
  let else_ n = first stmt (after [ Token.Else ] n)
end

module Case_label = struct
  let attributes = attributes

  let case n =
    match (kid_token (fun k -> k = Token.Default) n, first_kid expr n) with
    | Some _, _ -> Some Default
    | None, Some e -> Some (Case e)
    | None, None -> None
end

module Module_case = struct
  let case = Case_label.case
  let module_ n = first module_expr (after [ Token.Colon ] n)
end

module Me_switch = struct
  let condition n = first_kid expr n
  let cases = children Cst.ModuleCase
end

module Case_clause = struct
  let labels = children Cst.CaseLabel
  let body n = all_kids stmt n
end

module Switch_stmt = struct
  let header n = child Cst.CondHeader n
  let clauses = children Cst.CaseClause
end

module While_stmt = struct
  let header n = child Cst.CondHeader n
  let body n = first_kid stmt n
end

module Do_stmt = struct
  let body n = first_kid stmt n
  let header n = child Cst.CondHeader n
end

module For_stmt = struct
  (* The first clause is always a node, so the condition is what comes after
     it and before the header's own `;`. *)
  let clauses n =
    match Option.map (after [ Token.LParen ]) (child Cst.ForHeader n) with
    | Some (Node.Node init :: rest) -> Some (init, rest)
    | Some (Node.Token _ :: _) | Some [] | None -> None

  let init_of c =
    match category c with
    | Decl d -> Some (For_declaration d)
    | Stmt (Stmt_expr e) -> Option.map (fun e -> For_expr e) (Expr_stmt.expr e)
    | Stmt (Stmt_empty _) -> Some For_nothing
    | Stmt
        ( Stmt_decl _ | Stmt_block _ | Stmt_return _ | Stmt_if _ | Stmt_switch _
        | Stmt_while _ | Stmt_do _ | Stmt_for _ | Stmt_break _ | Stmt_continue _
        | Stmt_defer _ | Stmt_fallthrough _ | Stmt_labeled _ | Stmt_error _ )
    | Error_tree _ | Whole_type _ | Specifier _ | Suffix _ | Expr _ | Either _
    | Module_type _ | Module_expr _ | Part ->
        None

  let init n = Option.bind (clauses n) (fun (init, _) -> init_of init)

  let condition n =
    Option.bind (clauses n) (fun (_, rest) ->
        first expr (take_until [ Token.Semi ] rest))

  let step n =
    Option.bind (clauses n) (fun (_, rest) ->
        first expr (drop_through [ Token.Semi ] rest))

  let body n = first_kid stmt n
end

module Break_stmt = struct
  let label = ident
end

module Continue_stmt = struct
  let label = ident
end

module Defer_stmt = struct
  let body n = first_kid stmt n
end

module Labeled_stmt = struct
  let label = ident
  let body n = first_kid stmt n
end

module Expr_lit = struct
  let tokens n = kid_tokens (fun _ -> true) n
end

module Expr_path = struct
  let path n = child Cst.Path n
  let type_args n = Option.map type_args (child Cst.TypeArgs n)
end

module Expr_paren = struct
  let inner n = first_kid expr n
end

let operator n =
  List.map (fun (t : Node.token) -> t.token.kind) (Node.tokens (syntax n))

let binary_op : Token.kind list -> binary_op option = function
  | [ Token.Star ] -> Some Mul
  | [ Slash ] -> Some Div
  | [ Percent ] -> Some Rem
  | [ Plus ] -> Some Add
  | [ Minus ] -> Some Sub
  | [ Shl ] -> Some Shl
  | [ Gt; Gt ] -> Some Shr
  | [ Lt ] -> Some Lt
  | [ Gt ] -> Some Gt
  | [ Le ] -> Some Le
  | [ Gt; Eq ] -> Some Ge
  | [ EqEq ] -> Some Eq
  | [ Ne ] -> Some Ne
  | [ Amp ] -> Some Bit_and
  | [ Caret ] -> Some Bit_xor
  | [ Bar ] -> Some Bit_or
  | [ AmpAmp ] -> Some And
  | [ BarBar ] -> Some Or
  | _ -> None

let assign_op : Token.kind list -> assign_op option = function
  | [ Token.Eq ] -> Some Assign
  | [ StarEq ] -> Some (Compound Mul)
  | [ SlashEq ] -> Some (Compound Div)
  | [ PercentEq ] -> Some (Compound Rem)
  | [ PlusEq ] -> Some (Compound Add)
  | [ MinusEq ] -> Some (Compound Sub)
  | [ ShlEq ] -> Some (Compound Shl)
  | [ Gt; Gt; Eq ] -> Some (Compound Shr)
  | [ AmpEq ] -> Some (Compound Bit_and)
  | [ CaretEq ] -> Some (Compound Bit_xor)
  | [ BarEq ] -> Some (Compound Bit_or)
  | _ -> None

let prefix_op : Token.kind list -> prefix_op option = function
  | [ Token.PlusPlus ] -> Some Pre_increment
  | [ MinusMinus ] -> Some Pre_decrement
  | [ Amp ] -> Some Address_of
  | [ Star ] -> Some Dereference
  | [ Plus ] -> Some Plus
  | [ Minus ] -> Some Negate
  | [ Tilde ] -> Some Bit_not
  | [ Bang ] -> Some Not
  | _ -> None

let postfix_op : Token.kind list -> postfix_op option = function
  | [ Token.PlusPlus ] -> Some Post_increment
  | [ MinusMinus ] -> Some Post_decrement
  | _ -> None

module Expr_prefix = struct
  let op n = prefix_op (operator n)
  let operand n = first_kid expr n
end

module Expr_postfix = struct
  let op n = postfix_op (operator n)
  let operand n = first_kid expr n
end

module Expr_binary = struct
  let lhs = nth_expr 0
  let op n = binary_op (operator n)
  let rhs = nth_expr 1
end

module Expr_assign = struct
  let target = nth_expr 0
  let op n = assign_op (operator n)
  let value = nth_expr 1
end

module Expr_cond = struct
  let condition = nth_expr 0
  let then_ = nth_expr 1
  let else_ = nth_expr 2
end

module Expr_call = struct
  let callee n = first_kid expr n
  let args n = Option.fold ~none:[] ~some:(all_kids expr) (child Cst.ArgList n)
end

module Expr_index = struct
  let base = nth_expr 0
  let index = nth_expr 1
end

module Expr_field = struct
  let base n = first_kid expr n

  let access n =
    List.find_map
      (fun (t : Node.token) ->
        match t.token.kind with
        | Token.Dot -> Some Access
        | Token.QuestionDot -> Some Optional_access
        | _ -> None)
      (Node.tokens (syntax n))

  let name = ident
end

module Expr_slice = struct
  let base n = first expr (take_until [ Token.LBracket ] (kids n))

  let low n =
    first expr (take_until [ Token.DotDot ] (after [ Token.LBracket ] n))

  let high n = first expr (after [ Token.DotDot ] n)
end

module Expr_sizeof = struct
  let operand n = first_kid operand n
end

module Expr_alignof = struct
  let operand n = first_kid operand n
end

module Expr_compound = struct
  let ty n = first_kid operand n
  let initializer_ n = child Cst.EBraced n
end

module Expr_macro = struct
  let name n = kid_token (function Token.Macro_name _ -> true | _ -> false) n

  let arguments n =
    match (child Cst.MacroArgs n, child Cst.ELit n) with
    | Some args, _ -> Arguments (all_kids operand args)
    | None, Some string -> String_argument string
    | None, None -> No_arguments
end

module Macro_decl = struct
  let attributes = attributes
  let invocation n = child Cst.EMacro n
end

module Expr_braced = struct
  let items = children Cst.InitItem
end

module Init_item = struct
  let designators = children Cst.Designator
  let value n = first_kid expr n
end

module Designator = struct
  let designation n =
    match (ident n, first_kid expr n) with
    | Some name, _ -> Some (Designate_member name)
    | None, Some index -> Some (Designate_index index)
    | None, None -> None
end
