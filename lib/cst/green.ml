type kind =
  | File
  | ErrorTree
      (** tokens the parser could not place, or a construct it rejected *)
  | TypeDef  (** [type N<T> = T;] or the abstract [type N;] *)
  | VarDecl  (** specifiers, a [Type] unless it is inferred, then [Variable]s *)
  | Variable  (** [name] or [name = initializer] *)
  | FnDecl
      (** a function declaration, or a definition when it ends in a [Block] *)
  | TypeParams
  | TypeParam
  | ParamList
  | Param
  | Variadic  (** [...] at the end of a parameter list *)
  | StaticAssert
  | MacroDecl  (** an [EMacro] and [;] where a declaration is expected *)
  | AttrDecl  (** [[[...]];] *)
  | ModuleDecl
      (** [module], a name, then [FunctorParams], a [ModuleAscription], and a
          [ModuleBody], or [=] and a module expression, or [;] alone *)
  | ModuleTypeDecl
      (** [module type], a name, then an [MtBody], or [=] and a module type *)
  | ModuleBody  (** [{ declarations }] *)
  | FunctorParams
  | FunctorParam  (** [name : module-type] *)
  | ModuleAscription  (** [: module-type] *)
  | MtPath  (** a module type named by a [Path] *)
  | MtWith  (** [S<N = T>]: a [Path] and [TypeBindings] *)
  | MtBody  (** [{ declarations }]: a module type written in place *)
  | TypeBindings
  | TypeBinding  (** [N = T] *)
  | MePath  (** a module named by a [Path] *)
  | MeApply  (** [f(a, b)]: a [Path] and [ModuleArgs] *)
  | ModuleArgs  (** [(a, b)] of [Path]s *)
  | MeSwitch  (** [switch (e) { ... }] of [ModuleCase]s *)
  | ModuleCase  (** [case e:] or [default:], a module expression, [;] *)
  | UsingDecl
      (** [using], then [module] and a [Path], or a [Path] with perhaps [::] and
          [UsingNames] *)
  | UsingNames  (** [{a, b}] *)
  | AttrSpec  (** [[[a, b(c)]]] *)
  | Attr
  | AttrArgs  (** balanced tokens in parentheses *)
  | Alignas
  | Type
      (** a whole type: qualifier tokens, a specifier node, then suffix nodes
          and qualifier tokens in source order *)
  | TyBasic  (** a run of keywords: [void], [unsigned long] *)
  | TyName  (** a [Path] and its [TypeArgs] *)
  | Path
  | TypeArgs
  | AutoArg  (** [auto] as a type argument *)
  | TyStruct
  | TyEnum
  | TyEnumUnion
  | TyTag  (** [struct m::name]: a tag from a C header *)
  | TyTypeof
  | MemberList
  | Member
  | MemberDeclarator
      (** a member's name and bit-field width, either of which can be missing *)
  | EnumeratorList
  | Enumerator
  | PointerSuffix
  | OptionalSuffix
  | ArraySuffix
  | FnSuffix
  | TypeOrExpr
      (** a [Path], then [NeutralIndex] and [NeutralArgs] groups: a type or an
          expression, which name resolution decides *)
  | NeutralIndex  (** [[e]]: an array length, or an index *)
  | NeutralArgs  (** [(a, b)] of [TypeOrExpr]s: parameter types, or arguments *)
  | Block
  | ReturnStmt
  | ExprStmt
  | AssignStmt
      (** a target, an assignment operator and a value, then [;] unless it is
          one of a [ForList] *)
  | EmptyStmt
  | IfStmt
      (** [if], a [CondHeader], a statement, then [else] and a statement *)
  | CondHeader
      (** [(e)], [(declaration e)] or [(T x = e)]: a declaration and a
          condition, either of which can be missing *)
  | SwitchStmt  (** [switch], a [CondHeader], then [CaseClause]s in braces *)
  | CaseClause  (** [CaseLabel]s, then the block items they share *)
  | CaseLabel
      (** [case e:], [case p:] with a [CasePattern], or [default:], after its
          attributes *)
  | CasePattern  (** [.c], [.c(x)] or [.c( *x)] *)
  | WhileStmt
  | DoStmt
  | ForStmt
  | LoopStmt  (** [loop], then a [Block] *)
  | ForHeader
      (** [(], a declaration or a [ForList] or an [EmptyStmt], a condition, [;],
          a [ForList], [)] *)
  | ForList
      (** expressions and [AssignStmt]s separated by commas, then [;] in the
          first clause *)
  | BreakStmt
  | ContinueStmt
  | DeferStmt
  | LabeledStmt  (** [name:], then a loop or a [switch] *)
  | ELit
  | EPath
  | EParen
  | EPrefix
  | EPostfix
  | EBinary  (** the operator is one to three tokens: [>] [>] is [>>] *)
  | ECond
  | ECall
  | ArgList
  | EIndex
  | ESlice  (** [xs[a..b]], either bound optional *)
  | ESizeof
      (** [sizeof], then an expression, or parentheses around a [Type] or a
          [TypeOrExpr] *)
  | EAlignof
  | ECompound  (** [(T){ ... }]: a [Type] or [TypeOrExpr], then an [EBraced] *)
  | ECast  (** [(T)x]: a [Type] or [TypeOrExpr], then an expression *)
  | EMember
  | EMacro  (** [#name], [#name "string"] or [#name(a, T)] *)
  | MacroArgs  (** each a [Type], a [TypeOrExpr] or an expression *)
  | EBraced
  | InitItem  (** [Designator]s and [=], then a value *)
  | Designator

type t = { kind : kind; children : child list }
and child = Token of Token.t | Tree of t
