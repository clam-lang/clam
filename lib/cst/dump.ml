open Green

let kind_name = function
  | File -> "File"
  | ErrorTree -> "ErrorTree"
  | TypeDef -> "TypeDef"
  | VarDecl -> "VarDecl"
  | Variable -> "Variable"
  | FnDecl -> "FnDecl"
  | TypeParams -> "TypeParams"
  | TypeParam -> "TypeParam"
  | ParamList -> "ParamList"
  | Param -> "Param"
  | Variadic -> "Variadic"
  | StaticAssert -> "StaticAssert"
  | MacroDecl -> "MacroDecl"
  | AttrDecl -> "AttrDecl"
  | ModuleDecl -> "ModuleDecl"
  | ModuleTypeDecl -> "ModuleTypeDecl"
  | ModuleBody -> "ModuleBody"
  | FunctorParams -> "FunctorParams"
  | FunctorParam -> "FunctorParam"
  | ModuleAscription -> "ModuleAscription"
  | MtPath -> "MtPath"
  | MtWith -> "MtWith"
  | MtBody -> "MtBody"
  | TypeBindings -> "TypeBindings"
  | TypeBinding -> "TypeBinding"
  | MePath -> "MePath"
  | MeApply -> "MeApply"
  | ModuleArgs -> "ModuleArgs"
  | MeSwitch -> "MeSwitch"
  | ModuleCase -> "ModuleCase"
  | UsingDecl -> "UsingDecl"
  | UsingNames -> "UsingNames"
  | AttrSpec -> "AttrSpec"
  | Attr -> "Attr"
  | AttrArgs -> "AttrArgs"
  | Alignas -> "Alignas"
  | Type -> "Type"
  | TyBasic -> "TyBasic"
  | TyName -> "TyName"
  | Path -> "Path"
  | TypeArgs -> "TypeArgs"
  | AutoArg -> "AutoArg"
  | TyStruct -> "TyStruct"
  | TyEnum -> "TyEnum"
  | TyEnumUnion -> "TyEnumUnion"
  | TyTag -> "TyTag"
  | TyTypeof -> "TyTypeof"
  | MemberList -> "MemberList"
  | Member -> "Member"
  | MemberDeclarator -> "MemberDeclarator"
  | EnumeratorList -> "EnumeratorList"
  | Enumerator -> "Enumerator"
  | PointerSuffix -> "PointerSuffix"
  | OptionalSuffix -> "OptionalSuffix"
  | ArraySuffix -> "ArraySuffix"
  | FnSuffix -> "FnSuffix"
  | TypeOrExpr -> "TypeOrExpr"
  | NeutralIndex -> "NeutralIndex"
  | NeutralArgs -> "NeutralArgs"
  | Block -> "Block"
  | ReturnStmt -> "ReturnStmt"
  | ExprStmt -> "ExprStmt"
  | AssignStmt -> "AssignStmt"
  | EmptyStmt -> "EmptyStmt"
  | IfStmt -> "IfStmt"
  | CondHeader -> "CondHeader"
  | SwitchStmt -> "SwitchStmt"
  | CaseClause -> "CaseClause"
  | CaseLabel -> "CaseLabel"
  | CasePattern -> "CasePattern"
  | WhileStmt -> "WhileStmt"
  | DoStmt -> "DoStmt"
  | ForStmt -> "ForStmt"
  | LoopStmt -> "LoopStmt"
  | ForHeader -> "ForHeader"
  | ForList -> "ForList"
  | BreakStmt -> "BreakStmt"
  | ContinueStmt -> "ContinueStmt"
  | DeferStmt -> "DeferStmt"
  | LabeledStmt -> "LabeledStmt"
  | ELit -> "ELit"
  | EPath -> "EPath"
  | EParen -> "EParen"
  | EPrefix -> "EPrefix"
  | EPostfix -> "EPostfix"
  | EBinary -> "EBinary"
  | ECond -> "ECond"
  | ECall -> "ECall"
  | ArgList -> "ArgList"
  | EIndex -> "EIndex"
  | ESlice -> "ESlice"
  | ESizeof -> "ESizeof"
  | EAlignof -> "EAlignof"
  | ECompound -> "ECompound"
  | ECast -> "ECast"
  | EMember -> "EMember"
  | EMacro -> "EMacro"
  | MacroArgs -> "MacroArgs"
  | EBraced -> "EBraced"
  | InitItem -> "InitItem"
  | Designator -> "Designator"

let pp_kind ppf kind = Format.pp_print_string ppf (kind_name kind)

let pp_token ppf (t : Token.t) =
  Format.fprintf ppf "'%a'" Token.pp_spelling t.kind

let pp ppf tree =
  let all_tokens =
    List.for_all (function Token _ -> true | Tree _ -> false)
  in
  let rec go indent tree =
    Format.fprintf ppf "%*s%a" indent "" pp_kind tree.kind;
    if all_tokens tree.children then (
      tree.children
      |> List.iter (function
        | Token t -> Format.fprintf ppf " %a" pp_token t
        | Tree _ -> ());
      Format.pp_print_char ppf '\n')
    else (
      Format.pp_print_char ppf '\n';
      tree.children
      |> List.iter (function
        | Token t -> Format.fprintf ppf "%*s%a\n" (indent + 2) "" pp_token t
        | Tree t -> go (indent + 2) t))
  in
  go 0 tree

let to_string = Format.asprintf "%a" pp
