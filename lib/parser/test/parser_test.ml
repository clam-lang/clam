module C = Cst

let rec tokens_of (tree : C.t) =
  List.concat_map
    (function C.Token t -> [ t ] | C.Tree t -> tokens_of t)
    tree.children

let parse src =
  let { Lexer.tokens; diagnostics = lex_diagnostics; comments = _ } =
    Lexer.run src
  in
  match Parser.parse_file tokens with
  | exception Parser.Stuck msg -> print_endline ("STUCK: " ^ msg)
  | tree, diagnostics ->
      print_string (C.Dump.to_string tree);
      let expected =
        List.filter (fun (t : Token.t) -> t.kind <> Token.Eof) tokens
      in
      if tokens_of tree <> expected then print_endline "LOSSY: tokens missing";
      List.iter
        (fun d -> print_endline (Source.Diagnostic.render ~file:"t" ~src d))
        (lex_diagnostics @ diagnostics)

let%expect_test "basic types" =
  parse
    {xx|void a;
unsigned long long b;
bool c;
long double _Complex d;
_Decimal64 e;
signed char f;|xx};
  [%expect
    {|
    File
      VarDecl
        Type
          TyBasic 'void'
        Variable 'a'
        ';'
      VarDecl
        Type
          TyBasic 'unsigned' 'long' 'long'
        Variable 'b'
        ';'
      VarDecl
        Type
          TyBasic 'bool'
        Variable 'c'
        ';'
      VarDecl
        Type
          TyBasic 'long' 'double' '_Complex'
        Variable 'd'
        ';'
      VarDecl
        Type
          TyBasic '_Decimal64'
        Variable 'e'
        ';'
      VarDecl
        Type
          TyBasic 'signed' 'char'
        Variable 'f'
        ';'
    |}]

let%expect_test "type names and type arguments" =
  parse
    {xx|Node a;
m::Vec<int> b;
Vec<Vec<int>> c;
m::Map<K, V>* d;
Pair<auto, int[3]> e;|xx};
  [%expect
    {|
    File
      VarDecl
        Type
          TyName
            Path 'Node'
        Variable 'a'
        ';'
      VarDecl
        Type
          TyName
            Path 'm' '::' 'Vec'
            TypeArgs
              '<'
              Type
                TyBasic 'int'
              '>'
        Variable 'b'
        ';'
      VarDecl
        Type
          TyName
            Path 'Vec'
            TypeArgs
              '<'
              Type
                TyName
                  Path 'Vec'
                  TypeArgs
                    '<'
                    Type
                      TyBasic 'int'
                    '>'
              '>'
        Variable 'c'
        ';'
      VarDecl
        Type
          TyName
            Path 'm' '::' 'Map'
            TypeArgs
              '<'
              Type
                TyName
                  Path 'K'
              ','
              Type
                TyName
                  Path 'V'
              '>'
          PointerSuffix '*'
        Variable 'd'
        ';'
      VarDecl
        Type
          TyName
            Path 'Pair'
            TypeArgs
              '<'
              AutoArg 'auto'
              ','
              Type
                TyBasic 'int'
                ArraySuffix
                  '['
                  ELit '3'
                  ']'
              '>'
        Variable 'e'
        ';'
    |}]

let%expect_test "pointer, optional, slice and array suffixes" =
  parse
    {xx|Node*? a;
int[] b;
int[3][4] c;
int[][3] d;
int[*] e = { 1, 2 };
void(Event* ev)*[] f;|xx};
  [%expect
    {|
    File
      VarDecl
        Type
          TyName
            Path 'Node'
          PointerSuffix '*'
          OptionalSuffix '?'
        Variable 'a'
        ';'
      VarDecl
        Type
          TyBasic 'int'
          ArraySuffix '[' ']'
        Variable 'b'
        ';'
      VarDecl
        Type
          TyBasic 'int'
          ArraySuffix
            '['
            ELit '3'
            ']'
          ArraySuffix
            '['
            ELit '4'
            ']'
        Variable 'c'
        ';'
      VarDecl
        Type
          TyBasic 'int'
          ArraySuffix '[' ']'
          ArraySuffix
            '['
            ELit '3'
            ']'
        Variable 'd'
        ';'
      VarDecl
        Type
          TyBasic 'int'
          ArraySuffix '[' '*' ']'
        Variable
          'e'
          '='
          EBraced
            '{'
            InitItem
              ELit '1'
            ','
            InitItem
              ELit '2'
            '}'
        ';'
      VarDecl
        Type
          TyBasic 'void'
          FnSuffix
            '('
            Param
              Type
                TyName
                  Path 'Event'
                PointerSuffix '*'
              'ev'
            ')'
          PointerSuffix '*'
          ArraySuffix '[' ']'
        Variable 'f'
        ';'
    |}]

let%expect_test "qualifiers" =
  parse
    {xx|const char* a;
char const* b;
char* const* c;
const char[] d;
volatile int* restrict e;|xx};
  [%expect
    {|
    File
      VarDecl
        Type
          'const'
          TyBasic 'char'
          PointerSuffix '*'
        Variable 'a'
        ';'
      VarDecl
        Type
          TyBasic 'char'
          'const'
          PointerSuffix '*'
        Variable 'b'
        ';'
      VarDecl
        Type
          TyBasic 'char'
          PointerSuffix '*'
          'const'
          PointerSuffix '*'
        Variable 'c'
        ';'
      VarDecl
        Type
          'const'
          TyBasic 'char'
          ArraySuffix '[' ']'
        Variable 'd'
        ';'
      VarDecl
        Type
          'volatile'
          TyBasic 'int'
          PointerSuffix '*'
          'restrict'
        Variable 'e'
        ';'
    |}]

let%expect_test "function types" =
  parse
    {xx|int() a;
int(int, char*)* b;
int(char* fmt, ...)* c;
R(P)*? d;
void([[maybe_unused]] int x)* e;|xx};
  [%expect
    {|
    File
      VarDecl
        Type
          TyBasic 'int'
          FnSuffix '(' ')'
        Variable 'a'
        ';'
      VarDecl
        Type
          TyBasic 'int'
          FnSuffix
            '('
            Param
              Type
                TyBasic 'int'
            ','
            Param
              Type
                TyBasic 'char'
                PointerSuffix '*'
            ')'
          PointerSuffix '*'
        Variable 'b'
        ';'
      VarDecl
        Type
          TyBasic 'int'
          FnSuffix
            '('
            Param
              Type
                TyBasic 'char'
                PointerSuffix '*'
              'fmt'
            ','
            Variadic '...'
            ')'
          PointerSuffix '*'
        Variable 'c'
        ';'
      VarDecl
        Type
          TyName
            Path 'R'
          FnSuffix
            '('
            Param
              Type
                TyName
                  Path 'P'
            ')'
          PointerSuffix '*'
          OptionalSuffix '?'
        Variable 'd'
        ';'
      VarDecl
        Type
          TyBasic 'void'
          FnSuffix
            '('
            Param
              AttrSpec
                '['
                '['
                Attr 'maybe_unused'
                ']'
                ']'
              Type
                TyBasic 'int'
              'x'
            ')'
          PointerSuffix '*'
        Variable 'e'
        ';'
    |}]

let%expect_test "struct and union" =
  parse
    {xx|struct { int x; Node*? next; } a;
union { int i; float f; } b;
struct {} c;|xx};
  [%expect
    {|
    File
      VarDecl
        Type
          TyStruct
            'struct'
            MemberList
              '{'
              Member
                Type
                  TyBasic 'int'
                Field 'x'
                ';'
              Member
                Type
                  TyName
                    Path 'Node'
                  PointerSuffix '*'
                  OptionalSuffix '?'
                Field 'next'
                ';'
              '}'
        Variable 'a'
        ';'
      VarDecl
        Type
          TyStruct
            'union'
            MemberList
              '{'
              Member
                Type
                  TyBasic 'int'
                Field 'i'
                ';'
              Member
                Type
                  TyBasic 'float'
                Field 'f'
                ';'
              '}'
        Variable 'b'
        ';'
      VarDecl
        Type
          TyStruct
            'struct'
            MemberList '{' '}'
        Variable 'c'
        ';'
    |}]

let%expect_test "members: bit-fields, lists, anonymous members" =
  parse
    {xx|type T = struct {
  unsigned a : 3, b : 5;
  int : 0;
  struct { int x; };
  [[deprecated]] alignas(8) char c;
  static_assert(sizeof_int == 4, "int");
};|xx};
  [%expect
    {|
    File
      TypeDef
        'type'
        'T'
        '='
        Type
          TyStruct
            'struct'
            MemberList
              '{'
              Member
                Type
                  TyBasic 'unsigned'
                Field
                  'a'
                  ':'
                  ELit '3'
                ','
                Field
                  'b'
                  ':'
                  ELit '5'
                ';'
              Member
                Type
                  TyBasic 'int'
                Field
                  ':'
                  ELit '0'
                ';'
              Member
                Type
                  TyStruct
                    'struct'
                    MemberList
                      '{'
                      Member
                        Type
                          TyBasic 'int'
                        Field 'x'
                        ';'
                      '}'
                ';'
              Member
                AttrSpec
                  '['
                  '['
                  Attr 'deprecated'
                  ']'
                  ']'
                Alignas
                  'alignas'
                  '('
                  ELit '8'
                  ')'
                Type
                  TyBasic 'char'
                Field 'c'
                ';'
              StaticAssert
                'static_assert'
                '('
                EBinary
                  EPath
                    Path 'sizeof_int'
                  '=='
                  ELit '4'
                ','
                '"int"'
                ')'
                ';'
              '}'
        ';'
    |}]

let%expect_test "enums" =
  parse
    {xx|type Color = enum { red, green = 2, blue, };
type Small = enum : unsigned char { a [[deprecated]] = 1 };|xx};
  [%expect
    {|
    File
      TypeDef
        'type'
        'Color'
        '='
        Type
          TyEnum
            'enum'
            EnumeratorList
              '{'
              Enumerator 'red'
              ','
              Enumerator
                'green'
                '='
                ELit '2'
              ','
              Enumerator 'blue'
              ','
              '}'
        ';'
      TypeDef
        'type'
        'Small'
        '='
        Type
          TyEnum
            'enum'
            ':'
            Type
              TyBasic 'unsigned' 'char'
            EnumeratorList
              '{'
              Enumerator
                'a'
                AttrSpec
                  '['
                  '['
                  Attr 'deprecated'
                  ']'
                  ']'
                '='
                ELit '1'
              '}'
        ';'
    |}]

let%expect_test "enum union" =
  parse
    {xx|type Shape = enum union { Circle circle; Rect rect; void none; };
type S = enum union : unsigned char { int a; };|xx};
  [%expect
    {|
    File
      TypeDef
        'type'
        'Shape'
        '='
        Type
          TyEnumUnion
            'enum'
            'union'
            MemberList
              '{'
              Member
                Type
                  TyName
                    Path 'Circle'
                Field 'circle'
                ';'
              Member
                Type
                  TyName
                    Path 'Rect'
                Field 'rect'
                ';'
              Member
                Type
                  TyBasic 'void'
                Field 'none'
                ';'
              '}'
        ';'
      TypeDef
        'type'
        'S'
        '='
        Type
          TyEnumUnion
            'enum'
            'union'
            ':'
            Type
              TyBasic 'unsigned' 'char'
            MemberList
              '{'
              Member
                Type
                  TyBasic 'int'
                Field 'a'
                ';'
              '}'
        ';'
    |}]

let%expect_test "C tags" =
  parse {xx|struct libc::stat a;
union m::u* b;
enum a::b::color c;|xx};
  [%expect
    {|
    File
      VarDecl
        Type
          TyTag
            'struct'
            Path 'libc' '::' 'stat'
        Variable 'a'
        ';'
      VarDecl
        Type
          TyTag
            'union'
            Path 'm' '::' 'u'
          PointerSuffix '*'
        Variable 'b'
        ';'
      VarDecl
        Type
          TyTag
            'enum'
            Path 'a' '::' 'b' '::' 'color'
        Variable 'c'
        ';'
    |}]

let%expect_test "typeof" =
  parse
    {xx|typeof(int*) a;
typeof(x) b;
typeof(m::xs[3]) c;
typeof(x + 1) d;
typeof_unqual(const T) e;
typeof(f(1)) g;|xx};
  [%expect
    {|
    File
      VarDecl
        Type
          TyTypeof
            'typeof'
            '('
            Type
              TyBasic 'int'
              PointerSuffix '*'
            ')'
        Variable 'a'
        ';'
      VarDecl
        Type
          TyTypeof
            'typeof'
            '('
            TypeOrExpr
              Path 'x'
            ')'
        Variable 'b'
        ';'
      VarDecl
        Type
          TyTypeof
            'typeof'
            '('
            TypeOrExpr
              Path 'm' '::' 'xs'
              '['
              ELit '3'
              ']'
            ')'
        Variable 'c'
        ';'
      VarDecl
        Type
          TyTypeof
            'typeof'
            '('
            EBinary
              EPath
                Path 'x'
              '+'
              ELit '1'
            ')'
        Variable 'd'
        ';'
      VarDecl
        Type
          TyTypeof
            'typeof_unqual'
            '('
            Type
              'const'
              TyName
                Path 'T'
            ')'
        Variable 'e'
        ';'
      VarDecl
        Type
          TyTypeof
            'typeof'
            '('
            ECall
              EPath
                Path 'f'
              ArgList
                '('
                ELit '1'
                ')'
            ')'
        Variable 'g'
        ';'
    |}]

let%expect_test "type definitions" =
  parse
    {xx|type N = int;
type Pair<T, U> = struct { T first; U second; };
type Abstract;
type Box<T>;
[[deprecated]] type Old = int*;|xx};
  [%expect
    {|
    File
      TypeDef
        'type'
        'N'
        '='
        Type
          TyBasic 'int'
        ';'
      TypeDef
        'type'
        'Pair'
        TypeParams
          '<'
          TypeParam 'T'
          ','
          TypeParam 'U'
          '>'
        '='
        Type
          TyStruct
            'struct'
            MemberList
              '{'
              Member
                Type
                  TyName
                    Path 'T'
                Field 'first'
                ';'
              Member
                Type
                  TyName
                    Path 'U'
                Field 'second'
                ';'
              '}'
        ';'
      TypeDef 'type' 'Abstract' ';'
      TypeDef
        'type'
        'Box'
        TypeParams
          '<'
          TypeParam 'T'
          '>'
        ';'
      TypeDef
        AttrSpec
          '['
          '['
          Attr 'deprecated'
          ']'
          ']'
        'type'
        'Old'
        '='
        Type
          TyBasic 'int'
          PointerSuffix '*'
        ';'
    |}]

let%expect_test "variables" =
  parse
    {xx|int a;
int* a, b = 1, c;
static thread_local int d = 0;
extern int e;
constexpr int f = 3;
auto g = 1;
register auto int h;
alignas(16) char[64] i;
alignas(T) int j;|xx};
  [%expect
    {|
    File
      VarDecl
        Type
          TyBasic 'int'
        Variable 'a'
        ';'
      VarDecl
        Type
          TyBasic 'int'
          PointerSuffix '*'
        Variable 'a'
        ','
        Variable
          'b'
          '='
          ELit '1'
        ','
        Variable 'c'
        ';'
      VarDecl
        'static'
        'thread_local'
        Type
          TyBasic 'int'
        Variable
          'd'
          '='
          ELit '0'
        ';'
      VarDecl
        'extern'
        Type
          TyBasic 'int'
        Variable 'e'
        ';'
      VarDecl
        'constexpr'
        Type
          TyBasic 'int'
        Variable
          'f'
          '='
          ELit '3'
        ';'
      VarDecl
        'auto'
        Variable
          'g'
          '='
          ELit '1'
        ';'
      VarDecl
        'register'
        'auto'
        Type
          TyBasic 'int'
        Variable 'h'
        ';'
      VarDecl
        Alignas
          'alignas'
          '('
          ELit '16'
          ')'
        Type
          TyBasic 'char'
          ArraySuffix
            '['
            ELit '64'
            ']'
        Variable 'i'
        ';'
      VarDecl
        Alignas
          'alignas'
          '('
          TypeOrExpr
            Path 'T'
          ')'
        Type
          TyBasic 'int'
        Variable 'j'
        ';'
    |}]

let%expect_test "functions" =
  parse
    {xx|int f();
int g(int a, char*[] argv) { return a; }
extern int puts(char* s);
T id<T>(T x) { return x; }
void h<T, U>(T, U);
[[nodiscard]] inline int k([[maybe_unused]] int x);
int v(void);|xx};
  [%expect
    {|
    File
      FnDecl
        Type
          TyBasic 'int'
        'f'
        ParamList '(' ')'
        ';'
      FnDecl
        Type
          TyBasic 'int'
        'g'
        ParamList
          '('
          Param
            Type
              TyBasic 'int'
            'a'
          ','
          Param
            Type
              TyBasic 'char'
              PointerSuffix '*'
              ArraySuffix '[' ']'
            'argv'
          ')'
        Block
          '{'
          ReturnStmt
            'return'
            EPath
              Path 'a'
            ';'
          '}'
      FnDecl
        'extern'
        Type
          TyBasic 'int'
        'puts'
        ParamList
          '('
          Param
            Type
              TyBasic 'char'
              PointerSuffix '*'
            's'
          ')'
        ';'
      FnDecl
        Type
          TyName
            Path 'T'
        'id'
        TypeParams
          '<'
          TypeParam 'T'
          '>'
        ParamList
          '('
          Param
            Type
              TyName
                Path 'T'
            'x'
          ')'
        Block
          '{'
          ReturnStmt
            'return'
            EPath
              Path 'x'
            ';'
          '}'
      FnDecl
        Type
          TyBasic 'void'
        'h'
        TypeParams
          '<'
          TypeParam 'T'
          ','
          TypeParam 'U'
          '>'
        ParamList
          '('
          Param
            Type
              TyName
                Path 'T'
          ','
          Param
            Type
              TyName
                Path 'U'
          ')'
        ';'
      FnDecl
        AttrSpec
          '['
          '['
          Attr 'nodiscard'
          ']'
          ']'
        'inline'
        Type
          TyBasic 'int'
        'k'
        ParamList
          '('
          Param
            AttrSpec
              '['
              '['
              Attr 'maybe_unused'
              ']'
              ']'
            Type
              TyBasic 'int'
            'x'
          ')'
        ';'
      FnDecl
        Type
          TyBasic 'int'
        'v'
        ParamList
          '('
          Param
            Type
              TyBasic 'void'
          ')'
        ';'
    |}]

let%expect_test "static_assert and attribute declarations" =
  parse
    {xx|static_assert(1 == 1);
static_assert(a < b, "message");
[[gnu::flag, deprecated("why", 2), ]];
[[]] [[a]];|xx};
  [%expect
    {|
    File
      StaticAssert
        'static_assert'
        '('
        EBinary
          ELit '1'
          '=='
          ELit '1'
        ')'
        ';'
      StaticAssert
        'static_assert'
        '('
        EBinary
          EPath
            Path 'a'
          '<'
          EPath
            Path 'b'
        ','
        '"message"'
        ')'
        ';'
      AttrDecl
        AttrSpec
          '['
          '['
          Attr 'gnu' '::' 'flag'
          ','
          Attr
            'deprecated'
            AttrArgs '(' '"why"' ',' '2' ')'
          ','
          ']'
          ']'
        ';'
      AttrDecl
        AttrSpec '[' '[' ']' ']'
        AttrSpec
          '['
          '['
          Attr 'a'
          ']'
          ']'
        ';'
    |}]

let%expect_test "declaration or expression" =
  parse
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
  Vec<int> v = {};
  R(int)* p;
  m::T y, z;
}|xx};
  [%expect
    {|
    File
      FnDecl
        Type
          TyBasic 'void'
        'f'
        ParamList '(' ')'
        Block
          '{'
          VarDecl
            Type
              TyName
                Path 'T'
              PointerSuffix '*'
            Variable 'x'
            ';'
          VarDecl
            Type
              TyName
                Path 'foo'
              FnSuffix
                '('
                Param
                  Type
                    TyName
                      Path 'a'
                ','
                Param
                  Type
                    TyName
                      Path 'b'
                ')'
              PointerSuffix '*'
            Variable 'c'
            ';'
          VarDecl
            Type
              TyName
                Path 'a'
                TypeArgs
                  '<'
                  Type
                    TyName
                      Path 'b'
                  '>'
            Variable 'c'
            ';'
          ExprStmt
            ECall
              EPath
                Path 'T'
              ArgList
                '('
                EPath
                  Path 'x'
                ')'
            ';'
          ExprStmt
            EAssign
              EPath
                Path 'x'
              '='
              ELit '1'
            ';'
          ExprStmt
            ECall
              EPath
                Path 'f'
              ArgList
                '('
                EPath
                  Path 'x'
                ')'
            ';'
          ExprStmt
            EBinary
              EBinary
                EPath
                  Path 'a'
                '*'
                EPath
                  Path 'b'
              '+'
              EPath
                Path 'c'
            ';'
          ExprStmt
            EAssign
              EIndex
                EPath
                  Path 'xs'
                '['
                EPath
                  Path 'i'
                ']'
              '='
              ELit '3'
            ';'
          VarDecl
            Type
              TyName
                Path 'T'
              ArraySuffix
                '['
                ELit '4'
                ']'
            Variable 'buf'
            ';'
          VarDecl
            Type
              TyName
                Path 'Vec'
                TypeArgs
                  '<'
                  Type
                    TyBasic 'int'
                  '>'
            Variable
              'v'
              '='
              EBraced '{' '}'
            ';'
          VarDecl
            Type
              TyName
                Path 'R'
              FnSuffix
                '('
                Param
                  Type
                    TyBasic 'int'
                ')'
              PointerSuffix '*'
            Variable 'p'
            ';'
          VarDecl
            Type
              TyName
                Path 'm' '::' 'T'
            Variable 'y'
            ','
            Variable 'z'
            ';'
          '}'
    |}]

let%expect_test "more declaration or expression" =
  parse
    {xx|void f() {
  a * b(c);
  a * b(1);
  f(1);
  a ? b : c;
  a.b * c;
  p[i](x);
  T? o;
  a < b;
  xs[sizeof_int] = 3;
  int x;
  const T y = 1;
  struct { int a; } s;
  type L = int;
  static_assert(1);
  static int n;
  auto k = 2;
}|xx};
  [%expect
    {|
    File
      FnDecl
        Type
          TyBasic 'void'
        'f'
        ParamList '(' ')'
        Block
          '{'
          FnDecl
            Type
              TyName
                Path 'a'
              PointerSuffix '*'
            'b'
            ParamList
              '('
              Param
                Type
                  TyName
                    Path 'c'
              ')'
            ';'
          ExprStmt
            EBinary
              EPath
                Path 'a'
              '*'
              ECall
                EPath
                  Path 'b'
                ArgList
                  '('
                  ELit '1'
                  ')'
            ';'
          ExprStmt
            ECall
              EPath
                Path 'f'
              ArgList
                '('
                ELit '1'
                ')'
            ';'
          ExprStmt
            ECond
              EPath
                Path 'a'
              '?'
              EPath
                Path 'b'
              ':'
              EPath
                Path 'c'
            ';'
          ExprStmt
            EBinary
              EField
                EPath
                  Path 'a'
                '.'
                'b'
              '*'
              EPath
                Path 'c'
            ';'
          ExprStmt
            ECall
              EIndex
                EPath
                  Path 'p'
                '['
                EPath
                  Path 'i'
                ']'
              ArgList
                '('
                EPath
                  Path 'x'
                ')'
            ';'
          VarDecl
            Type
              TyName
                Path 'T'
              OptionalSuffix '?'
            Variable 'o'
            ';'
          ExprStmt
            EBinary
              EPath
                Path 'a'
              '<'
              EPath
                Path 'b'
            ';'
          ExprStmt
            EAssign
              EIndex
                EPath
                  Path 'xs'
                '['
                EPath
                  Path 'sizeof_int'
                ']'
              '='
              ELit '3'
            ';'
          VarDecl
            Type
              TyBasic 'int'
            Variable 'x'
            ';'
          VarDecl
            Type
              'const'
              TyName
                Path 'T'
            Variable
              'y'
              '='
              ELit '1'
            ';'
          VarDecl
            Type
              TyStruct
                'struct'
                MemberList
                  '{'
                  Member
                    Type
                      TyBasic 'int'
                    Field 'a'
                    ';'
                  '}'
            Variable 's'
            ';'
          TypeDef
            'type'
            'L'
            '='
            Type
              TyBasic 'int'
            ';'
          StaticAssert
            'static_assert'
            '('
            ELit '1'
            ')'
            ';'
          VarDecl
            'static'
            Type
              TyBasic 'int'
            Variable 'n'
            ';'
          VarDecl
            'auto'
            Variable
              'k'
              '='
              ELit '2'
            ';'
          '}'
    |}]

let%expect_test "blocks and statements" =
  parse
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
    {|
    File
      FnDecl
        Type
          TyBasic 'int'
        'f'
        ParamList '(' ')'
        Block
          '{'
          EmptyStmt ';'
          Block
            '{'
            VarDecl
              Type
                TyBasic 'int'
              Variable 'x'
              ';'
            Block '{' '}'
            '}'
          ReturnStmt 'return' ';'
          ReturnStmt
            'return'
            EPath
              Path 'x'
            ';'
          VarDecl
            AttrSpec
              '['
              '['
              Attr 'maybe_unused'
              ']'
              ']'
            Type
              TyBasic 'int'
            Variable 'y'
            ';'
          AttrDecl
            AttrSpec
              '['
              '['
              Attr 'a'
              ']'
              ']'
            ';'
          ExprStmt
            AttrSpec
              '['
              '['
              Attr 'b'
              ']'
              ']'
            ECall
              EPath
                Path 'f'
              ArgList '(' ')'
            ';'
          Block
            AttrSpec
              '['
              '['
              Attr 'c'
              ']'
              ']'
            '{'
            '}'
          '}'
    |}]

