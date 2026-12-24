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
  | AttrDecl  (** [[[...]];] *)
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
  | Field
      (** a member's name and bit-field width, either of which can be missing *)
  | EnumeratorList
  | Enumerator
  | PointerSuffix
  | OptionalSuffix
  | ArraySuffix
  | FnSuffix
  | TypeOrExpr
      (** a [Path], then [[e]] any number of times: a type or an expression,
          which name resolution decides *)
  | Block
  | ReturnStmt
  | ExprStmt
  | EmptyStmt
  | ELit
  | EPath
  | EParen
  | EPrefix
  | EPostfix
  | EBinary  (** the operator is one to three tokens: [>] [>] is [>>] *)
  | EAssign
  | ECond
  | ECall
  | ArgList
  | EIndex
  | EField
  | EBraced
  | InitItem  (** [Designator]s and [=], then a value *)
  | Designator

type t = { kind : kind; children : child list }
and child = Token of Token.t | Tree of t
