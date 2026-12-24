open Ast

let parse src =
  let { Lexer.tokens; diagnostics; comments = _ } = Lexer.run src in
  let tree, parse_diagnostics = Parser.parse_file tokens in
  List.iter
    (fun d -> print_endline (Source.Diagnostic.render ~file:"t" ~src d))
    (diagnostics @ parse_diagnostics);
  tree

let tok = function Some t -> text t | None -> "?"
let opt f = function Some x -> f x | None -> "?"
let words ts = String.concat " " (List.map text ts)

let form head parts =
  "(" ^ String.concat " " (head :: List.filter (( <> ) "") parts) ^ ")"

let path_s p = String.concat "::" (List.map text (Path.segments p))

let binary_op_s = function
  | Mul -> "*"
  | Div -> "/"
  | Rem -> "%"
  | Add -> "+"
  | Sub -> "-"
  | Shl -> "<<"
  | Shr -> ">>"
  | Lt -> "<"
  | Gt -> ">"
  | Le -> "<="
  | Ge -> ">="
  | Eq -> "=="
  | Ne -> "!="
  | Bit_and -> "&"
  | Bit_xor -> "^"
  | Bit_or -> "|"
  | And -> "&&"
  | Or -> "||"

let assign_op_s = function Assign -> "=" | Compound op -> binary_op_s op ^ "="

let prefix_op_s = function
  | Pre_increment -> "pre++"
  | Pre_decrement -> "pre--"
  | Address_of -> "&"
  | Dereference -> "*"
  | Plus -> "+"
  | Negate -> "-"
  | Bit_not -> "~"
  | Not -> "!"

let postfix_op_s = function
  | Post_increment -> "post++"
  | Post_decrement -> "post--"

let attr_s a =
  let name =
    match Attr.prefix a with
    | Some p -> text p ^ "::" ^ tok (Attr.name a)
    | None -> tok (Attr.name a)
  in
  match Attr.arguments a with
  | Some args -> form name (List.map text args)
  | None -> name

let attrs_s specs =
  match List.concat_map Attr_spec.attrs specs with
  | [] -> ""
  | attrs -> form "attrs" (List.map attr_s attrs)

let rec ty_s = function
  | Ty_specifier s -> specifier_s s
  | Ty_qualified { qualifiers; ty } -> form (words qualifiers) [ ty_s ty ]
  | Ty_pointer { pointee; suffix = _ } -> form "ptr" [ ty_s pointee ]
  | Ty_optional { inner; suffix = _ } -> form "opt" [ ty_s inner ]
  | Ty_array { length; elem; suffix = _ } ->
      form "array" [ length_s length; ty_s elem ]
  | Ty_slice { elem; suffix = _ } -> form "slice" [ ty_s elem ]
  | Ty_function { suffix; result } ->
      form "fn"
        (ty_s result
        :: (List.map param_s (Fn_suffix.params suffix)
           @ [ Option.fold ~none:"" ~some:text (Fn_suffix.variadic suffix) ]))

and length_s = function Length e -> expr_s e | Length_inferred -> "*"
and type_s t = opt ty_s (Type.structure t)

and specifier_s = function
  | Spec_basic b -> (
      match Ty_basic.keywords b with
      | [ k ] -> text k
      | ks -> "[" ^ words ks ^ "]")
  | Spec_name n -> (
      match Ty_name.args n with
      | [] -> opt path_s (Ty_name.path n)
      | args -> form (opt path_s (Ty_name.path n)) (List.map type_arg_s args))
  | Spec_struct s ->
      form
        (match Ty_struct.kind s with
        | Some Struct -> "struct"
        | Some Union -> "union"
        | None -> "?")
        (List.map member_s (Ty_struct.members s))
  | Spec_enum e ->
      form "enum"
        (Option.fold ~none:""
           ~some:(fun t -> form ":" [ type_s t ])
           (Ty_enum.underlying e)
        :: List.map enumerator_s (Ty_enum.enumerators e))
  | Spec_enum_union e ->
      form "enum-union"
        (Option.fold ~none:""
           ~some:(fun t -> form ":" [ type_s t ])
           (Ty_enum_union.underlying e)
        :: List.map member_s (Ty_enum_union.members e))
  | Spec_tag t ->
      form "tag"
        [
          (match Ty_tag.kind t with
          | Some Tag_struct -> "struct"
          | Some Tag_union -> "union"
          | Some Tag_enum -> "enum"
          | None -> "?");
          opt path_s (Ty_tag.path t);
        ]
  | Spec_typeof t ->
      form
        (match Ty_typeof.kind t with
        | Some Typeof -> "typeof"
        | Some Typeof_unqual -> "typeof_unqual"
        | None -> "?")
        [ opt operand_s (Ty_typeof.operand t) ]
  | Spec_error _ -> "<error>"

and type_arg_s = function Arg_type t -> type_s t | Arg_auto _ -> "auto"

and operand_s = function
  | Operand_type t -> form "type" [ type_s t ]
  | Operand_expr e -> form "expr" [ expr_s e ]
  | Operand_either e ->
      form "either"
        [
          form "type" [ opt either_type_s (Type_or_expr.as_type e) ];
          form "expr" [ opt either_expr_s (Type_or_expr.as_expr e) ];
        ]

and either_type_s = function
  | Either_name p -> path_s p
  | Either_array { length; elem } ->
      form "array" [ opt expr_s length; either_type_s elem ]
  | Either_function { result; params } ->
      form "fn" (either_type_s result :: List.map either_type_s params)

and either_expr_s = function
  | Either_path p -> path_s p
  | Either_index { base; index } ->
      form "index" [ either_expr_s base; opt expr_s index ]
  | Either_call { callee; args } ->
      form "call" (either_expr_s callee :: List.map either_expr_s args)

and alignas_s a = form "alignas" [ opt operand_s (Alignas.operand a) ]

and member_s = function
  | Member_fields m ->
      form "member"
        ((attrs_s (Member.attributes m) :: List.map alignas_s (Member.alignas m))
        @ (opt type_s (Member.ty m) :: List.map field_s (Member.fields m)))
  | Member_static_assert s -> static_assert_s s
  | Member_error _ -> "<error>"

and field_s f =
  match (Field.name f, Field.width f) with
  | name, Some w -> form ":" [ Option.fold ~none:"_" ~some:text name; expr_s w ]
  | name, None -> tok name

and enumerator_s e =
  match (Enumerator.value e, attrs_s (Enumerator.attributes e)) with
  | None, "" -> tok (Enumerator.name e)
  | value, attrs ->
      form
        (tok (Enumerator.name e))
        [ attrs; Option.fold ~none:"" ~some:expr_s value ]

and param_s p =
  form "param"
    [
      attrs_s (Param.attributes p);
      opt type_s (Param.ty p);
      Option.fold ~none:"" ~some:text (Param.name p);
    ]

and static_assert_s s =
  form "static_assert"
    [
      opt expr_s (Static_assert.condition s);
      Option.fold ~none:"" ~some:text (Static_assert.message s);
    ]

and expr_s = function
  | Expr_lit l -> words (Expr_lit.tokens l)
  | Expr_path p -> (
      let path = opt path_s (Expr_path.path p) in
      match Expr_path.type_args p with
      | Some args -> form (path ^ "::<>") (List.map type_arg_s args)
      | None -> path)
  | Expr_paren p -> form "paren" [ opt expr_s (Expr_paren.inner p) ]
  | Expr_prefix p ->
      form
        (opt prefix_op_s (Expr_prefix.op p))
        [ opt expr_s (Expr_prefix.operand p) ]
  | Expr_postfix p ->
      form
        (opt postfix_op_s (Expr_postfix.op p))
        [ opt expr_s (Expr_postfix.operand p) ]
  | Expr_binary b ->
      form
        (opt binary_op_s (Expr_binary.op b))
        [ opt expr_s (Expr_binary.lhs b); opt expr_s (Expr_binary.rhs b) ]
  | Expr_assign a ->
      form
        (opt assign_op_s (Expr_assign.op a))
        [ opt expr_s (Expr_assign.target a); opt expr_s (Expr_assign.value a) ]
  | Expr_cond c ->
      form "?:"
        [
          opt expr_s (Expr_cond.condition c);
          opt expr_s (Expr_cond.then_ c);
          opt expr_s (Expr_cond.else_ c);
        ]
  | Expr_call c ->
      form "call"
        (opt expr_s (Expr_call.callee c) :: List.map expr_s (Expr_call.args c))
  | Expr_index i ->
      form "index"
        [ opt expr_s (Expr_index.base i); opt expr_s (Expr_index.index i) ]
  | Expr_field f ->
      form
        (match Expr_field.access f with
        | Some Access -> "."
        | Some Optional_access -> "?."
        | None -> "?")
        [ opt expr_s (Expr_field.base f); tok (Expr_field.name f) ]
  | Expr_slice s ->
      form "slice"
        [
          opt expr_s (Expr_slice.base s);
          Option.fold ~none:"_" ~some:expr_s (Expr_slice.low s);
          Option.fold ~none:"_" ~some:expr_s (Expr_slice.high s);
        ]
  | Expr_sizeof s -> form "sizeof" [ opt operand_s (Expr_sizeof.operand s) ]
  | Expr_alignof a -> form "alignof" [ opt operand_s (Expr_alignof.operand a) ]
  | Expr_compound c ->
      form "compound"
        [
          opt operand_s (Expr_compound.ty c);
          opt (fun b -> expr_s (Expr_braced b)) (Expr_compound.initializer_ c);
        ]
  | Expr_macro m -> macro_s m
  | Expr_braced b -> form "braced" (List.map init_item_s (Expr_braced.items b))
  | Expr_error _ -> "<error>"

and macro_s m =
  form
    (tok (Expr_macro.name m))
    (match Expr_macro.arguments m with
    | No_arguments -> []
    | String_argument s -> [ expr_s (Expr_lit s) ]
    | Arguments args -> List.map operand_s args)

and init_item_s i =
  match Init_item.designators i with
  | [] -> opt expr_s (Init_item.value i)
  | ds ->
      form "=" (List.map designator_s ds @ [ opt expr_s (Init_item.value i) ])

and designator_s d =
  match Designator.designation d with
  | Some (Designate_member name) -> "." ^ text name
  | Some (Designate_index e) -> form "at" [ expr_s e ]
  | None -> "?"

let type_params_s = function
  | [] -> ""
  | ps -> form "type-params" (List.map (fun p -> tok (Type_param.name p)) ps)

let variable_s v =
  match Variable.initializer_ v with
  | Some e -> form (tok (Variable.name v)) [ expr_s e ]
  | None -> tok (Variable.name v)

let rec decl_s = function
  | Decl_type t ->
      form "type"
        [
          attrs_s (Type_def.attributes t);
          tok (Type_def.name t);
          type_params_s (Type_def.type_params t);
          Option.fold ~none:"abstract" ~some:type_s (Type_def.ty t);
        ]
  | Decl_var v ->
      form "var"
        (attrs_s (Var_decl.attributes v)
         :: words (Var_decl.specifiers v)
         :: List.map alignas_s (Var_decl.alignas v)
        @ Option.fold ~none:"inferred" ~some:type_s (Var_decl.ty v)
          :: List.map variable_s (Var_decl.variables v))
  | Decl_fn f ->
      form "fn"
        [
          attrs_s (Fn_decl.attributes f);
          words (Fn_decl.specifiers f);
          tok (Fn_decl.name f);
          type_params_s (Fn_decl.type_params f);
          form "params"
            (List.map param_s (Fn_decl.params f)
            @ [ Option.fold ~none:"" ~some:text (Fn_decl.variadic f) ]);
          opt type_s (Fn_decl.result f);
          Option.fold ~none:"" ~some:block_s (Fn_decl.body f);
        ]
  | Decl_static_assert s -> static_assert_s s
  | Decl_macro m ->
      form "macro-declaration"
        [
          attrs_s (Macro_decl.attributes m);
          opt macro_s (Macro_decl.invocation m);
        ]
  | Decl_attr a ->
      form "attribute-declaration" [ attrs_s (Attr_decl.attributes a) ]
  | Decl_error _ -> "<error>"

and block_s b =
  form "block" (attrs_s (Block.attributes b) :: List.map stmt_s (Block.stmts b))

(* A declaration and a block print their own attributes. *)
and stmt_s s =
  match (s, attrs_s (stmt_attributes s)) with
  | (Stmt_decl _ | Stmt_block _), _ | _, "" -> bare_stmt_s s
  | _, attrs -> form "attributed" [ attrs; bare_stmt_s s ]

and bare_stmt_s = function
  | Stmt_decl d -> decl_s d
  | Stmt_block b -> block_s b
  | Stmt_return r ->
      form "return" [ Option.fold ~none:"" ~some:expr_s (Return_stmt.value r) ]
  | Stmt_expr e -> form "expr" [ opt expr_s (Expr_stmt.expr e) ]
  | Stmt_empty _ -> "(empty)"
  | Stmt_if i ->
      form "if"
        [
          opt header_s (If_stmt.header i);
          opt stmt_s (If_stmt.then_ i);
          Option.fold ~none:"" ~some:stmt_s (If_stmt.else_ i);
        ]
  | Stmt_switch s ->
      form "switch"
        (opt header_s (Switch_stmt.header s)
        :: List.map clause_s (Switch_stmt.clauses s))
  | Stmt_while w ->
      form "while"
        [ opt header_s (While_stmt.header w); opt stmt_s (While_stmt.body w) ]
  | Stmt_do d ->
      form "do" [ opt stmt_s (Do_stmt.body d); opt header_s (Do_stmt.header d) ]
  | Stmt_for f ->
      form "for"
        [
          opt for_init_s (For_stmt.init f);
          Option.fold ~none:"_" ~some:expr_s (For_stmt.condition f);
          Option.fold ~none:"_" ~some:expr_s (For_stmt.step f);
          opt stmt_s (For_stmt.body f);
        ]
  | Stmt_break b ->
      form "break" [ Option.fold ~none:"" ~some:text (Break_stmt.label b) ]
  | Stmt_continue c ->
      form "continue"
        [ Option.fold ~none:"" ~some:text (Continue_stmt.label c) ]
  | Stmt_defer d -> form "defer" [ opt stmt_s (Defer_stmt.body d) ]
  | Stmt_fallthrough _ -> "(fallthrough)"
  | Stmt_labeled l ->
      form "label"
        [ tok (Labeled_stmt.label l); opt stmt_s (Labeled_stmt.body l) ]
  | Stmt_error _ -> "<error>"

and header_s h =
  form "header"
    [
      Option.fold ~none:"" ~some:decl_s (Cond_header.declaration h);
      Option.fold ~none:"" ~some:expr_s (Cond_header.condition h);
    ]

and clause_s c =
  form "clause"
    (List.map label_s (Case_clause.labels c)
    @ List.map stmt_s (Case_clause.body c))

and label_s l =
  let attrs = attrs_s (Case_label.attributes l) in
  match Case_label.case l with
  | Some (Case e) -> form "case" [ attrs; expr_s e ]
  | Some Default -> form "default" [ attrs ]
  | None -> "?"

and for_init_s = function
  | For_declaration d -> decl_s d
  | For_expr e -> expr_s e
  | For_nothing -> "_"

let show src =
  match file (Cst.Node.root (parse src)) with
  | Some f -> List.iter (fun d -> print_endline (decl_s d)) (File.decls f)
  | None -> print_endline "not a file"

let%expect_test "a function that returns an integer" =
  show "int main() { return 0; }";
  [%expect {| (fn main (params) int (block (return 0))) |}]

let%expect_test "basic types" =
  show {xx|void a;
unsigned long long b;
bool c;
long double _Complex d;|xx};
  [%expect
    {|
    (var void a)
    (var [unsigned long long] b)
    (var bool c)
    (var [long double _Complex] d)
    |}]

let%expect_test "type names and type arguments" =
  show
    {xx|Node a;
m::Vec<int> b;
Vec<Vec<int>> c;
m::Map<K, V>* d;
Pair<auto, int[3]> e;|xx};
  [%expect
    {|
    (var Node a)
    (var (m::Vec int) b)
    (var (Vec (Vec int)) c)
    (var (ptr (m::Map K V)) d)
    (var (Pair auto (array 3 int)) e)
    |}]

let%expect_test "suffixes apply left to right" =
  show
    {xx|Node*? a;
Node?* b;
int[]* c;
int*[] d;
void(Event* ev)*[] e;
int(int)*(char)* f;
R(P)*? g;|xx};
  [%expect
    {|
    (var (opt (ptr Node)) a)
    (var (ptr (opt Node)) b)
    (var (ptr (slice int)) c)
    (var (slice (ptr int)) d)
    (var (slice (ptr (fn void (param (ptr Event) ev)))) e)
    (var (ptr (fn (ptr (fn int (param int))) (param char))) f)
    (var (opt (ptr (fn R (param P)))) g)
    |}]

let%expect_test "a run of bracket suffixes reads in C order" =
  show
    {xx|int[3][4] a;
int[][3] b;
int[3][] c;
int[2][3][4] d;
int[3]*[4][5] e;
int[*][2] f;
int[n + 1][m] g;|xx};
  [%expect
    {|
    (var (array 3 (array 4 int)) a)
    (var (slice (array 3 int)) b)
    (var (array 3 (slice int)) c)
    (var (array 2 (array 3 (array 4 int))) d)
    (var (array 4 (array 5 (ptr (array 3 int)))) e)
    (var (array * (array 2 int)) f)
    (var (array (+ n 1) (array m int)) g)
    |}]

let%expect_test "qualifiers" =
  show
    {xx|const char* a;
char const* b;
char* const c;
char* const* d;
const char[] e;
int[3] const f;
int[3][4] const g;
const volatile int h;
const int const* restrict volatile i;
T? const j;
int() const k;|xx};
  [%expect
    {|
    (var (ptr (const char)) a)
    (var (ptr (const char)) b)
    (var (const (ptr char)) c)
    (var (ptr (const (ptr char))) d)
    (var (slice (const char)) e)
    (var (const (array 3 int)) f)
    (var (const (array 3 (array 4 int))) g)
    (var (const volatile int) h)
    (var (restrict volatile (ptr (const const int))) i)
    (var (const (opt T)) j)
    (var (const (fn int)) k)
    |}]

let%expect_test "function types" =
  show
    {xx|int() a;
int(int, char*)* b;
int(char* fmt, ...)* c;
void([[maybe_unused]] int x)* d;
int(int(int)* f)* e;|xx};
  [%expect
    {|
    (var (fn int) a)
    (var (ptr (fn int (param int) (param (ptr char)))) b)
    (var (ptr (fn int (param (ptr char) fmt) ...)) c)
    (var (ptr (fn void (param (attrs maybe_unused) int x))) d)
    (var (ptr (fn int (param (ptr (fn int (param int))) f))) e)
    |}]

let%expect_test "struct and union" =
  show
    {xx|struct { int x; Node*? next; } a;
union { int i; float f; } b;
struct {} c;
type T = struct {
  unsigned a : 3, b : 5;
  int : 0;
  struct { int x; };
  [[deprecated]] alignas(8) char c;
  static_assert(n == 4, "int");
};|xx};
  [%expect
    {|
    (var (struct (member int x) (member (opt (ptr Node)) next)) a)
    (var (union (member int i) (member float f)) b)
    (var (struct) c)
    (type T (struct (member unsigned (: a 3) (: b 5)) (member int (: _ 0)) (member (struct (member int x))) (member (attrs deprecated) (alignas (expr 8)) char c) (static_assert (== n 4) "int")))
    |}]

let%expect_test "enums and enum unions" =
  show
    {xx|type Color = enum { red, green = 2, blue, };
type Small = enum : unsigned char { a [[deprecated]] = 1 };
type Shape = enum union { Circle circle; Rect rect; void none; };
type S = enum union : unsigned char { int a; };|xx};
  [%expect
    {|
    (type Color (enum red (green 2) blue))
    (type Small (enum (: [unsigned char]) (a (attrs deprecated) 1)))
    (type Shape (enum-union (member Circle circle) (member Rect rect) (member void none)))
    (type S (enum-union (: [unsigned char]) (member int a)))
    |}]

let%expect_test "C tags" =
  show {xx|struct libc::stat a;
union m::u* b;
enum a::b::color c;|xx};
  [%expect
    {|
    (var (tag struct libc::stat) a)
    (var (ptr (tag union m::u)) b)
    (var (tag enum a::b::color) c)
    |}]

let%expect_test "typeof and alignas operands" =
  show
    {xx|typeof(int*) a;
typeof(x) b;
typeof(m::xs[3][n]) c;
typeof(x + 1) d;
typeof_unqual(const T) e;
alignas(16) alignas(T) int f;|xx};
  [%expect
    {|
    (var (typeof (type (ptr int))) a)
    (var (typeof (either (type x) (expr x))) b)
    (var (typeof (either (type (array 3 (array n m::xs))) (expr (index (index m::xs 3) n)))) c)
    (var (typeof (expr (+ x 1))) d)
    (var (typeof_unqual (type (const T))) e)
    (var (alignas (expr 16)) (alignas (either (type T) (expr T))) int f)
    |}]

let%expect_test "type definitions" =
  show
    {xx|type N = int;
type Pair<T, U> = struct { T first; U second; };
type Abstract;
type Box<T>;
[[deprecated("old")]] type Old = int*;|xx};
  [%expect
    {|
    (type N int)
    (type Pair (type-params T U) (struct (member T first) (member U second)))
    (type Abstract abstract)
    (type Box (type-params T) abstract)
    (type (attrs (deprecated "old")) Old (ptr int))
    |}]

let%expect_test "variables" =
  show
    {xx|int a;
int* a, b = 1, c;
static thread_local int d = 0;
extern int e;
constexpr int f = 3;
auto g = 1;
register auto int h;|xx};
  [%expect
    {|
    (var int a)
    (var (ptr int) a (b 1) c)
    (var static thread_local int (d 0))
    (var extern int e)
    (var constexpr int (f 3))
    (var auto inferred (g 1))
    (var register auto int h)
    |}]

let%expect_test "functions" =
  show
    {xx|int f();
int g(int a, char*[] argv) { return a; }
extern int puts(char* s);
T id<T>(T x) { return x; }
void h<T, U>(T, U);
[[nodiscard]] inline int k([[maybe_unused]] int x);
int v(void);|xx};
  [%expect
    {|
    (fn f (params) int)
    (fn g (params (param int a) (param (slice (ptr char)) argv)) int (block (return a)))
    (fn extern puts (params (param (ptr char) s)) int)
    (fn id (type-params T) (params (param T x)) T (block (return x)))
    (fn h (type-params T U) (params (param T) (param U)) void)
    (fn (attrs nodiscard) inline k (params (param (attrs maybe_unused) int x)) int)
    (fn v (params (param void)) int)
    |}]

let%expect_test "static_assert and attribute declarations" =
  show
    {xx|static_assert(1 == 1);
static_assert(a < b, "message");
[[gnu::flag, deprecated("why", 2), ]];|xx};
  [%expect
    {|
    (static_assert (== 1 1))
    (static_assert (< a b) "message")
    (attribute-declaration (attrs gnu::flag (deprecated "why" , 2)))
    |}]

let%expect_test "declaration or expression" =
  show
    {xx|void f() {
  T * x;
  foo(a, b) * c;
  a < b > c;
  T (x);
  x = 1;
  f(x);
  a * b + c;
  xs[i] = 3;
  T[4] buf;
  a * b(c);
}|xx};
  [%expect
    {| (fn f (params) void (block (var (ptr T) x) (var (ptr (fn foo (param a) (param b))) c) (var (a b) c) (expr (call T x)) (expr (= x 1)) (expr (call f x)) (expr (+ (* a b) c)) (expr (= (index xs i) 3)) (var (array 4 T) buf) (fn b (params (param c)) (ptr a)))) |}]

let%expect_test "blocks and statements" =
  show
    {xx|int f() {
  ;
  { int x; { } }
  return;
  return x;
  [[maybe_unused]] int y;
  [[a]];
  [[b]] f();
  [[c]] { }
}|xx};
  [%expect
    {| (fn f (params) int (block (empty) (block (var int x) (block)) (return) (return x) (var (attrs maybe_unused) int y) (attribute-declaration (attrs a)) (attributed (attrs b) (expr (call f))) (block (attrs c)))) |}]

let%expect_test "if, loops and jumps" =
  show
    {xx|void f() {
  if (a) b(); else if (c) { d(); } else e();
  if (int n = g(); n > 0) return;
  if (T*? p = h()) use(p);
  if (a * b) return { .x = 1 };
  while (i < n) i++;
  do { i--; } while (i);
  for (int i = 0, j = 1; i < n; i++) continue;
  for (i = 0; ; ) break;
  for (;;) ;
  for (T* p = xs; p; p = p.next) { }
  outer: while (1) { inner: for (;;) { break outer; continue inner; } }
  defer free(p);
  defer { close(fd); }
  [[likely]] if (x) ;
}|xx};
  [%expect
    {| (fn f (params) void (block (if (header a) (expr (call b)) (if (header c) (block (expr (call d))) (expr (call e)))) (if (header (var int (n (call g))) (> n 0)) (return)) (if (header (var (opt (ptr T)) (p (call h)))) (expr (call use p))) (if (header (* a b)) (return (braced (= .x 1)))) (while (header (< i n)) (expr (post++ i))) (do (block (expr (post-- i))) (header i)) (for (var int (i 0) (j 1)) (< i n) (post++ i) (continue)) (for (= i 0) _ _ (break)) (for _ _ _ (empty)) (for (var (ptr T) (p xs)) p (= p (. p next)) (block)) (label outer (while (header 1) (block (label inner (for _ _ _ (block (break outer) (continue inner))))))) (defer (expr (call free p))) (defer (block (expr (call close fd)))) (attributed (attrs likely) (if (header x) (empty))))) |}]

let%expect_test "switch" =
  show
    {xx|void f() {
  switch (s) {
    case circle(r): area = r * r;
    case rect(*r): r.w = 0; fallthrough;
    case 1: case 2: [[a]] default: int x = 1; g(x); break;
    [[b]] case empty: { }
  }
  L: switch (int k = kind(); k) { }
}|xx};
  [%expect
    {| (fn f (params) void (block (switch (header s) (clause (case (call circle r)) (expr (= area (* r r)))) (clause (case (call rect (* r))) (expr (= (. r w) 0)) (fallthrough)) (clause (case 1) (case 2) (default (attrs a)) (var int (x 1)) (expr (call g x)) (break)) (clause (case (attrs b) empty) (block))) (label L (switch (header (var int (k (call kind))) k))))) |}]

let%expect_test "expressions" =
  show
    {xx|auto a = 1 + 2 * 3 - 4 / 5 % 6;
auto b = x << 1 >> 2;
auto c = x <= y != y >= z;
auto d = a & b ^ c | d && e || f;
auto e = c ? x : d ? y : z;
auto f = -x + !y - ~z + *p + &q + ++i + --j;
auto g = f(1, g(2))[3].x?.y++;
auto h = (x)--;
auto i = alloc::<int, auto>(a);
auto j = "s" "t";|xx};
  [%expect
    {|
    (var auto inferred (a (- (+ 1 (* 2 3)) (% (/ 4 5) 6))))
    (var auto inferred (b (>> (<< x 1) 2)))
    (var auto inferred (c (!= (<= x y) (>= y z))))
    (var auto inferred (d (|| (&& (| (^ (& a b) c) d) e) f)))
    (var auto inferred (e (?: c x (?: d y z))))
    (var auto inferred (f (+ (+ (+ (+ (- (+ (- x) (! y)) (~ z)) (* p)) (& q)) (pre++ i)) (pre-- j))))
    (var auto inferred (g (post++ (?. (. (index (call f 1 (call g 2)) 3) x) y))))
    (var auto inferred (h (post-- (paren x))))
    (var auto inferred (i (call (alloc::<> int auto) a)))
    (var auto inferred (j "s" "t"))
    |}]

let%expect_test "sizeof, alignof, slices and compound literals" =
  show
    {xx|auto a = sizeof(int*) + sizeof x.y + sizeof (x)[0];
auto b = alignof(T[4]);
auto c = xs[1..n] + xs[..n] + xs[1..] + xs[..];
auto d = (Point){ .x = 1 }.x;
auto e = (int[]){ 1, 2 };|xx};
  [%expect
    {|
    (var auto inferred (a (+ (+ (sizeof (type (ptr int))) (sizeof (expr (. x y)))) (sizeof (expr (index (paren x) 0))))))
    (var auto inferred (b (alignof (either (type (array 4 T)) (expr (index T 4))))))
    (var auto inferred (c (+ (+ (+ (slice xs 1 n) (slice xs _ n)) (slice xs 1 _)) (slice xs _ _))))
    (var auto inferred (d (. (compound (either (type Point) (expr Point)) (braced (= .x 1))) x)))
    (var auto inferred (e (compound (type (slice int)) (braced 1 2))))
    |}]

let%expect_test "an operand that is a type or an expression has both views" =
  show
    {xx|auto a = sizeof(x);
auto b = sizeof(m::x[2][3]);
auto c = sizeof(f(x, g(y)));
auto d = sizeof(f(x)[3][4](y));
auto e = (f()){};
typeof(f(x)) y;
typeof(f(x)*) z;
typeof(f(1)) w;|xx};
  [%expect
    {|
    (var auto inferred (a (sizeof (either (type x) (expr x)))))
    (var auto inferred (b (sizeof (either (type (array 2 (array 3 m::x))) (expr (index (index m::x 2) 3))))))
    (var auto inferred (c (sizeof (either (type (fn f x (fn g y))) (expr (call f x (call g y)))))))
    (var auto inferred (d (sizeof (either (type (fn (array 3 (array 4 (fn f x))) y)) (expr (call (index (index (call f x) 3) 4) y))))))
    (var auto inferred (e (compound (either (type (fn f)) (expr (call f))) (braced))))
    (var (typeof (either (type (fn f x)) (expr (call f x)))) y)
    (var (typeof (type (ptr (fn f (param x))))) z)
    (var (typeof (expr (call f 1))) w)
    |}]

let%expect_test "macro invocations" =
  show
    {xx|#error "unsupported";
[[a]] #check(int, 1 + 2);
auto a = #as(long, n) + #line - #bitcast(float, bits[0]);
auto b = #embed "logo" "png";
auto c = #embed("a")[0] + #sizeof_like(f(x), T*, { 1 });
void f() { #warning "todo"; log(#file, #func); #trace(); }|xx};
  [%expect
    {|
    (macro-declaration (#error "unsupported"))
    (macro-declaration (attrs a) (#check (type int) (expr (+ 1 2))))
    (var auto inferred (a (- (+ (#as (type long) (either (type n) (expr n))) (#line)) (#bitcast (type float) (either (type (array 0 bits)) (expr (index bits 0)))))))
    (var auto inferred (b (#embed "logo" "png")))
    (var auto inferred (c (+ (index (#embed (expr "a")) 0) (#sizeof_like (either (type (fn f x)) (expr (call f x))) (type (ptr T)) (expr (braced 1))))))
    (fn f (params) void (block (expr (#warning "todo")) (expr (call log (#file) (#func))) (expr (#trace))))
    |}]

let%expect_test "C spellings are errors, not other expressions" =
  show
    {xx|auto a = p->x + (int)y + (T)z;
auto b = c as long;
auto d = (e, f);
auto g = (x)(y) + (a) - b;
typedef int word;|xx};
  [%expect
    {|
    t:1:11: error: `->` must be written `.`
    t:1:17: error: a conversion must be written with the macro `#as`: `#as(int, y)`
    t:1:26: error: a conversion must be written with the macro `#as`: `#as(T, z)`
    t:2:12: error: a conversion must be written with the macro `#as`: `#as(T, x)`
    t:3:12: error: the comma operator is not supported yet
    t:5:1: error: there is no `typedef`: a type must be named with `type`
    (var auto inferred (a (+ (+ (? p x) <error>) <error>)))
    (var auto inferred (b <error>))
    (var auto inferred (d (paren <error>)))
    (var auto inferred (g (- (+ (call (paren x) y) (paren a)) b)))
    <error>
    |}]

let%expect_test "assignment" =
  show
    {xx|void f() {
  x = y = 1;
  x += 1; x -= 1; x *= 2; x /= 2; x %= 2;
  x <<= 1; x >>= 1; x &= 1; x ^= 1; x |= 1;
}|xx};
  [%expect
    {| (fn f (params) void (block (expr (= x (= y 1))) (expr (+= x 1)) (expr (-= x 1)) (expr (*= x 2)) (expr (/= x 2)) (expr (%= x 2)) (expr (<<= x 1)) (expr (>>= x 1)) (expr (&= x 1)) (expr (^= x 1)) (expr (|= x 1)))) |}]

let%expect_test "braced initializers" =
  show
    {xx|auto a = {};
P p = { 1, 2, };
P q = { .x = 1, .y.z = 2, [0] = 3, [1].w = { 4 } };|xx};
  [%expect
    {|
    (var auto inferred (a (braced)))
    (var P (p (braced 1 2)))
    (var P (q (braced (= .x 1) (= .y .z 2) (= (at 0) 3) (= (at 1) .w (braced 4)))))
    |}]

let%expect_test "broken code gives missing parts, not exceptions" =
  show
    {xx|int = ;
type = ;
int f(int, ;
struct { int : ; } s;
int[ x;
auto a = 1 + ;
auto b = f(;
int (*fp)(int);
) junk;
void g() { if (x) { } ) }|xx};
  [%expect
    {|
    t:1:5: error: expected a variable name, found `=`
    t:1:7: error: expected an expression, found `;`
    t:2:6: error: expected a type name, found `=`
    t:2:8: error: expected a type, found `;`
    t:3:12: error: expected `)`, found `;`
    t:4:16: error: expected an expression, found `;`
    t:5:7: error: expected `]`, found `;`
    t:6:14: error: expected an expression, found `;`
    t:7:12: error: expected `)`, found `;`
    t:8:5: error: a declared name must not be in parentheses
    t:9:1: error: expected a declaration, found `)`
    t:10:23: error: expected a statement, found `)`
    (var int (? <error>))
    (type ? ?)
    (fn f (params (param int)) int)
    (var (struct (member int (: _ <error>))) s)
    (var (array x int) ?)
    (var auto inferred (a (+ 1 <error>)))
    (var auto inferred (b (call f)))
    (var int ?)
    <error>
    (fn g (params) void (block (if (header x) (block)) <error>))
    |}]
