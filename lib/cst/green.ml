(** The tree of a file, from the top down. {!Cst} draws one. *)

(** What a node is. Each doc shows a piece of Clam that makes such a node, or
    what is in it.

    The groups, in order, are: the file and what is wrong in it, declarations,
    modules, attributes, types, what could be a type or an expression,
    statements (the names end in [Stmt]) and expressions (the names start with
    [E]).

    A node can lack any of its parts, where the program does. A correct program
    has no [ErrorTree]. *)
type kind =
  | File  (** the whole file: its declarations *)
  | ErrorTree
      (** tokens the parser could not place, or a construct it rejected. It is
          empty where an expression is missing, as after the `=` of `int x = ;`
      *)
  | TypeDef  (** [type N<T> = T;] or the abstract [type N;] *)
  | VarDecl
      (** `static int a = 1, b;`: specifiers, a [Type] unless it is inferred,
          then [Variable]s *)
  | Variable  (** [name] or [name = initializer] *)
  | FnDecl
      (** a function declaration, or a definition when it ends in a [Block] *)
  | TypeParams  (** the `<T, U>` after a name that is declared *)
  | TypeParam
  | ParamList
      (** the parentheses of a function that is declared, and the attributes
          after them: [(int n) [[unsequenced]]] *)
  | Param
      (** `int x`, or `int` alone: one of a [ParamList] or of an [FnSuffix] *)
  | Variadic  (** [...] at the end of a parameter list *)
  | StaticAssert  (** `static_assert(e, "message");` *)
  | MacroDecl  (** an [EMacro] and [;] where a declaration is expected *)
  | AttrDecl  (** [[[...]];] *)
  | ModuleDecl
      (** [module], a name, then [FunctorParams], a [ModuleAscription], and a
          [ModuleBody], or [=] and a module expression, or [;] alone *)
  | ModuleTypeDecl
      (** [module type], a name, then an [MtBody], or [=] and a module type *)
  | ModuleBody  (** [{ declarations }] *)
  | FunctorParams  (** `(p : S, q : T)` of [FunctorParam]s *)
  | FunctorParam  (** [name : module-type] *)
  | ModuleAscription  (** [: module-type] *)
  | MtPath  (** a module type named by a [Path] *)
  | MtWith  (** [S<N = T>]: a [Path] and [TypeBindings] *)
  | MtBody  (** [{ declarations }]: a module type written in place *)
  | TypeBindings  (** the `<N = T>` of an [MtWith] *)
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
  | Attr  (** [a], [m::a] or [b(c)], with [AttrArgs] *)
  | AttrArgs  (** balanced tokens in parentheses *)
  | Alignas  (** `alignas(16)` or `alignas(T)` *)
  | Type
      (** a whole type: qualifier tokens, a specifier node, then suffix nodes
          and qualifier tokens in source order. `const int*?` is `const`, a
          [TyBasic], a [PointerSuffix] and an [OptionalSuffix] *)
  | TyBasic  (** a run of keywords: [void], [unsigned long] *)
  | TyName  (** a [Path] and its [TypeArgs] *)
  | Path  (** [name] or [m::name] *)
  | TypeArgs  (** `<int, T>` *)
  | AutoArg  (** [auto] as a type argument *)
  | TyStruct  (** `struct` or `union`, and a [MemberList] *)
  | TyEnum
      (** `enum`, perhaps [:] and the [Type] it is based on, and an
          [EnumeratorList] *)
  | TyEnumUnion
      (** `enum union`, perhaps [:] and a [Type], and a [MemberList] *)
  | TyTag  (** [struct m::name]: a tag from a C header *)
  | TyTypeof  (** `typeof(x)` *)
  | MemberList  (** the [Member]s of a type, in braces *)
  | Member  (** `int a, b;`: a [Type] and [MemberDeclarator]s *)
  | MemberDeclarator
      (** a member's name and bit-field width, either of which can be missing:
          `flags : 3`, `x`, `: 0` *)
  | EnumeratorList  (** [Enumerator]s in braces *)
  | Enumerator  (** `RED` or `RED = 1` *)
  | PointerSuffix  (** the `*` of `int*` *)
  | OptionalSuffix  (** the `?` of `int*?` *)
  | ArraySuffix  (** the brackets of `int[4]`, `int[*]` or `int[]` *)
  | FnSuffix
      (** the `(int, char c)` of `int(int, char c)*`, of [Param]s, and the
          attributes after it *)
  | TypeOrExpr
      (** a [Path], then [NeutralIndex] and [NeutralArgs] groups: a type or an
          expression, which name resolution decides. It is the `T` of
          `sizeof(T)`, where `T` could also be a variable *)
  | NeutralIndex  (** [[e]]: an array length, or an index *)
  | NeutralArgs  (** [(a, b)] of [TypeOrExpr]s: parameter types, or arguments *)
  | Block  (** declarations and statements in braces *)
  | ReturnStmt
  | ExprStmt  (** `f(x);` *)
  | AssignStmt
      (** a target, an assignment operator and a value, then [;] unless it is
          one of a [ForList] *)
  | EmptyStmt  (** `;` alone *)
  | IfStmt
      (** [if], a [CondHeader], a statement, then [else] and a statement *)
  | CondHeader
      (** [(e)], [(declaration e)] or [(T x = e)]: a declaration and a
          condition, either of which can be missing. `(int n = f(); n > 0)` has
          both *)
  | SwitchStmt  (** [switch], a [CondHeader], then [CaseClause]s in braces *)
  | CaseClause
      (** [CaseLabel]s, then the block items they share: `case 1: case 2: g();`
      *)
  | CaseLabel
      (** [case e:], [case p:] with a [CasePattern], or [default:], after its
          attributes *)
  | CasePattern  (** [.c], [.c(x)] or [.c( *x)] *)
  | WhileStmt  (** `while`, a [CondHeader], then a statement *)
  | DoStmt  (** `do`, a statement, `while`, then a [CondHeader] and [;] *)
  | ForStmt  (** `for`, a [ForHeader], then a statement *)
  | LoopStmt  (** [loop], then a [Block] *)
  | ForHeader
      (** [(], a declaration or a [ForList] or an [EmptyStmt], a condition, [;],
          a [ForList], [)] *)
  | ForList
      (** expressions and [AssignStmt]s separated by commas, then [;] in the
          first clause: the `i++, n += i` of a `for` *)
  | BreakStmt  (** `break;` or `break outer;` *)
  | ContinueStmt  (** `continue;` or `continue outer;` *)
  | DeferStmt  (** `defer`, then a statement *)
  | LabeledStmt  (** [name:], then a loop or a [switch] *)
  | ELit
      (** a number, a character, `true`, `false`, `nullptr`, or a run of strings
      *)
  | EPath  (** a name: a [Path], and `::` and [TypeArgs] in `f::<int>` *)
  | EParen  (** `(e)` *)
  | EPrefix  (** `-x`, `*p`, `++i` *)
  | EPostfix  (** `i++`, `p!` *)
  | EBinary  (** the operator is one to three tokens: [>] [>] is [>>] *)
  | ECond  (** `a ? b : c` *)
  | ECall  (** `f(x)`: what is called, then an [ArgList] *)
  | ArgList
  | EIndex  (** `xs[i]` *)
  | ESlice  (** [xs[a..b]], either bound optional *)
  | ESizeof
      (** [sizeof], then an expression, or parentheses around a [Type] or a
          [TypeOrExpr] *)
  | EAlignof  (** `alignof(T)` *)
  | ECompound  (** [(T){ ... }]: a [Type] or [TypeOrExpr], then an [EBraced] *)
  | ECast  (** [(T)x]: a [Type] or [TypeOrExpr], then an expression *)
  | EMember  (** `p.x` *)
  | EMacro  (** [#name], [#name "string"] or [#name(a, T)] *)
  | MacroArgs  (** each a [Type], a [TypeOrExpr] or an expression *)
  | EBraced  (** a braced initializer, of [InitItem]s *)
  | InitItem
      (** [Designator]s and [=], then a value: `.x = 1`, `[2] = 1`, or `1` *)
  | Designator  (** the `.x` or `[2]` of an [InitItem] *)

type t = { kind : kind; children : child list; edges : edges option }
(** A node: what it is, and what is directly in it, in the order of the source.
    {!make} makes one. *)

and child = Token of Token.t | Tree of t

and edges = { first : Token.t; last : Token.t }
(** The first and the last token in a node, at any depth. There are none in a
    node with no token. *)

let edges_of_child = function
  | Token token -> Some { first = token; last = token }
  | Tree { edges; _ } -> edges

(** [make kind children] is a node. It keeps its edges, as to look for them
    would take longer the deeper they are: the last token of `a ? 1 : b ? 2 : c`
    is the last one of each `?:` in it. *)
let make kind children =
  let first = List.find_map edges_of_child children
  and last = List.find_map edges_of_child (List.rev children) in
  let edges =
    match (first, last) with
    | Some { first; _ }, Some { last; _ } -> Some { first; last }
    | Some _, None | None, (Some _ | None) -> None
  in
  { kind; children; edges }
