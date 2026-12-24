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
  | Field -> "Field"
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
  | EmptyStmt -> "EmptyStmt"
  | IfStmt -> "IfStmt"
  | CondHeader -> "CondHeader"
  | SwitchStmt -> "SwitchStmt"
  | CaseClause -> "CaseClause"
  | CaseLabel -> "CaseLabel"
  | WhileStmt -> "WhileStmt"
  | DoStmt -> "DoStmt"
  | ForStmt -> "ForStmt"
  | ForHeader -> "ForHeader"
  | BreakStmt -> "BreakStmt"
  | ContinueStmt -> "ContinueStmt"
  | DeferStmt -> "DeferStmt"
  | FallthroughStmt -> "FallthroughStmt"
  | LabeledStmt -> "LabeledStmt"
  | ELit -> "ELit"
  | EPath -> "EPath"
  | EParen -> "EParen"
  | EPrefix -> "EPrefix"
  | EPostfix -> "EPostfix"
  | EBinary -> "EBinary"
  | EAssign -> "EAssign"
  | ECond -> "ECond"
  | ECall -> "ECall"
  | ArgList -> "ArgList"
  | EIndex -> "EIndex"
  | ESlice -> "ESlice"
  | ESizeof -> "ESizeof"
  | EAlignof -> "EAlignof"
  | ECompound -> "ECompound"
  | EField -> "EField"
  | EMacro -> "EMacro"
  | MacroArgs -> "MacroArgs"
  | EBraced -> "EBraced"
  | InitItem -> "InitItem"
  | Designator -> "Designator"

let token_text (t : Token.t) = "'" ^ Token.spelling t.kind ^ "'"

let to_string tree =
  let buf = Buffer.create 256 in
  let all_tokens =
    List.for_all (function Token _ -> true | Tree _ -> false)
  in
  let rec go indent tree =
    Buffer.add_string buf (String.make indent ' ');
    Buffer.add_string buf (kind_name tree.kind);
    if all_tokens tree.children then (
      List.iter
        (function
          | Token t ->
              Buffer.add_char buf ' ';
              Buffer.add_string buf (token_text t)
          | Tree _ -> ())
        tree.children;
      Buffer.add_char buf '\n')
    else (
      Buffer.add_char buf '\n';
      List.iter
        (function
          | Token t ->
              Buffer.add_string buf (String.make (indent + 2) ' ');
              Buffer.add_string buf (token_text t);
              Buffer.add_char buf '\n'
          | Tree t -> go (indent + 2) t)
        tree.children)
  in
  go 0 tree;
  Buffer.contents buf
