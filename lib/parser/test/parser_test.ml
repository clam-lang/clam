open Show

let%expect_test "a function that returns an integer" =
  parse "int main() { return 0; }";
  [%expect
    {|
    File
      FnDecl
        Type
          TyBasic 'int'
        'main'
        ParamList '(' ')'
        Block
          '{'
          ReturnStmt
            'return'
            ELit '0'
            ';'
          '}'
    |}]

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
void([[maybe_unused]] int x)* e;
int(int)[[unsequenced]]* f;
int g(int n) [[unsequenced]];|xx};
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
      VarDecl
        Type
          TyBasic 'int'
          FnSuffix
            '('
            Param
              Type
                TyBasic 'int'
            ')'
            AttrSpec
              '['
              '['
              Attr 'unsequenced'
              ']'
              ']'
          PointerSuffix '*'
        Variable 'f'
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
            'n'
          ')'
          AttrSpec
            '['
            '['
            Attr 'unsequenced'
            ']'
            ']'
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
                MemberDeclarator 'x'
                ';'
              Member
                Type
                  TyName
                    Path 'Node'
                  PointerSuffix '*'
                  OptionalSuffix '?'
                MemberDeclarator 'next'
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
                MemberDeclarator 'i'
                ';'
              Member
                Type
                  TyBasic 'float'
                MemberDeclarator 'f'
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
                MemberDeclarator
                  'a'
                  ':'
                  ELit '3'
                ','
                MemberDeclarator
                  'b'
                  ':'
                  ELit '5'
                ';'
              Member
                Type
                  TyBasic 'int'
                MemberDeclarator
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
                        MemberDeclarator 'x'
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
                MemberDeclarator 'c'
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
                MemberDeclarator 'circle'
                ';'
              Member
                Type
                  TyName
                    Path 'Rect'
                MemberDeclarator 'rect'
                ';'
              Member
                Type
                  TyBasic 'void'
                MemberDeclarator 'none'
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
                MemberDeclarator 'a'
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
              NeutralIndex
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
                MemberDeclarator 'first'
                ';'
              Member
                Type
                  TyName
                    Path 'U'
                MemberDeclarator 'second'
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

let%expect_test "an inferred type with qualifiers" =
  parse
    {xx|const auto a = 1;
static auto volatile const b = 2;
const auto static c = 3;
auto const int d = 4;|xx};
  [%expect
    {|
    File
      VarDecl
        'const'
        'auto'
        Variable
          'a'
          '='
          ELit '1'
        ';'
      VarDecl
        'static'
        'auto'
        'volatile'
        'const'
        Variable
          'b'
          '='
          ELit '2'
        ';'
      VarDecl
        'const'
        'auto'
        'static'
        Variable
          'c'
          '='
          ELit '3'
        ';'
      VarDecl
        'auto'
        Type
          'const'
          TyBasic 'int'
        Variable
          'd'
          '='
          ELit '4'
        ';'
    |}]

let%expect_test "`auto` inside a larger type" =
  parse {xx|const auto* a = 1;
auto const* b = 2;
const auto int c = 3;|xx};
  [%expect
    {|
    File
      VarDecl
        Type 'const'
        Variable
        ErrorTree 'auto' '*' 'a' '=' '1'
        ';'
      VarDecl
        'auto'
        Type
          'const'
          PointerSuffix '*'
        Variable
          'b'
          '='
          ELit '2'
        ';'
      VarDecl
        Type 'const'
        Variable
        ErrorTree 'auto' 'int' 'c' '=' '3'
        ';'
    t:1:7: error: expected a type, found `auto`
    t:2:11: error: expected a type, found `*`
    t:3:7: error: expected a type, found `auto`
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
          ErrorTree 'void'
          ')'
        ';'
    t:7:7: error: `(void)` is not supported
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
          AssignStmt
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
          AssignStmt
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
  a < b && c > d;
  Node* find(Key);
  (a) ? b = c : d;
  a ? (b = c) : d;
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
                  EPath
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
              EMember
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
            EBinary
              EBinary
                EPath
                  Path 'a'
                '<'
                EPath
                  Path 'b'
              '&&'
              EBinary
                EPath
                  Path 'c'
                '>'
                EPath
                  Path 'd'
            ';'
          ExprStmt
            EBinary
              EPath
                Path 'Node'
              '*'
              ECall
                EPath
                  Path 'find'
                ArgList
                  '('
                  EPath
                    Path 'Key'
                  ')'
            ';'
          ExprStmt
            ECond
              EParen
                '('
                EPath
                  Path 'a'
                ')'
              '?'
              ErrorTree
                EPath
                  Path 'b'
                '='
                EPath
                  Path 'c'
              ':'
              EPath
                Path 'd'
            ';'
          ExprStmt
            ECond
              EPath
                Path 'a'
              '?'
              EParen
                '('
                ErrorTree
                  EPath
                    Path 'b'
                  '='
                  EPath
                    Path 'c'
                ')'
              ':'
              EPath
                Path 'd'
            ';'
          AssignStmt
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
                    MemberDeclarator 'a'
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
    t:12:11: error: cannot use an assignment in an expression
    t:13:10: error: cannot use an assignment in an expression
    |}]

let%expect_test "a function is not declared in a block" =
  parse
    {xx|void f() {
  int g(int);
  int h() { return 1; }
  T k(U x) { }
  Node* find(Key);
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
              TyBasic 'int'
            'g'
            ParamList
              '('
              Param
                Type
                  TyBasic 'int'
              ')'
            ';'
          FnDecl
            Type
              TyBasic 'int'
            'h'
            ParamList '(' ')'
            Block
              '{'
              ReturnStmt
                'return'
                ELit '1'
                ';'
              '}'
          FnDecl
            Type
              TyName
                Path 'T'
            'k'
            ParamList
              '('
              Param
                Type
                  TyName
                    Path 'U'
                'x'
              ')'
            Block '{' '}'
          ExprStmt
            EBinary
              EPath
                Path 'Node'
              '*'
              ECall
                EPath
                  Path 'find'
                ArgList
                  '('
                  EPath
                    Path 'Key'
                  ')'
            ';'
          '}'
    t:2:7: error: cannot declare a function inside a function
    t:3:7: error: cannot declare a function inside a function
    t:4:5: error: cannot declare a function inside a function
    |}]

let%expect_test "only the beginning decides" =
  parse
    {xx|void f() {
  a < b > (c);
  a ? b = c : d;
  if (a ? b = c : d) {}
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
          ExprStmt
            EBinary
              EBinary
                EPath
                  Path 'a'
                '<'
                EPath
                  Path 'b'
              '>'
              EParen
                '('
                EPath
                  Path 'c'
                ')'
            ';'
          VarDecl
            Type
              TyName
                Path 'a'
              OptionalSuffix '?'
            Variable
              'b'
              '='
              EPath
                Path 'c'
            ErrorTree ':' 'd'
            ';'
          IfStmt
            'if'
            CondHeader
              '('
              VarDecl
                Type
                  TyName
                    Path 'a'
                  OptionalSuffix '?'
                Variable
                  'b'
                  '='
                  EPath
                    Path 'c'
              ErrorTree ':' 'd'
              ')'
            Block '{' '}'
          '}'
    t:3:13: error: expected `;`, found `:`
    t:4:17: error: expected `)`, found `:`
    |}];
  errors
    {xx|void f() {
  check(lo < x, hi > (y));
  f(a < b, c > (d));
  a < b >= c;
  if (a < b >= c) {}
  switch (a ? b = c : d) { default: }
  for (a ? b = c : d;;) {}
  while (a ? b = c : d) {}
  x = a ? b = c : d;
}|xx};
  [%expect
    {|
    t:6:21: error: expected `)`, found `:`
    t:7:18: error: expected `;`, found `:`
    t:8:20: error: expected `)`, found `:`
    t:9:13: error: cannot use an assignment in an expression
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

let%expect_test "if and else" =
  parse
    {xx|void f() {
  if (a) b(); else if (c) { } else d();
  if (int n = g(); n > 0) return;
  if (T*? p = h()) use(p);
  if (a * b) ;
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
          IfStmt
            'if'
            CondHeader
              '('
              EPath
                Path 'a'
              ')'
            ExprStmt
              ECall
                EPath
                  Path 'b'
                ArgList '(' ')'
              ';'
            'else'
            IfStmt
              'if'
              CondHeader
                '('
                EPath
                  Path 'c'
                ')'
              Block '{' '}'
              'else'
              ExprStmt
                ECall
                  EPath
                    Path 'd'
                  ArgList '(' ')'
                ';'
          IfStmt
            'if'
            CondHeader
              '('
              VarDecl
                Type
                  TyBasic 'int'
                Variable
                  'n'
                  '='
                  ECall
                    EPath
                      Path 'g'
                    ArgList '(' ')'
                ';'
              EBinary
                EPath
                  Path 'n'
                '>'
                ELit '0'
              ')'
            ReturnStmt 'return' ';'
          IfStmt
            'if'
            CondHeader
              '('
              VarDecl
                Type
                  TyName
                    Path 'T'
                  PointerSuffix '*'
                  OptionalSuffix '?'
                Variable
                  'p'
                  '='
                  ECall
                    EPath
                      Path 'h'
                    ArgList '(' ')'
              ')'
            ExprStmt
              ECall
                EPath
                  Path 'use'
                ArgList
                  '('
                  EPath
                    Path 'p'
                  ')'
              ';'
          IfStmt
            'if'
            CondHeader
              '('
              EBinary
                EPath
                  Path 'a'
                '*'
                EPath
                  Path 'b'
              ')'
            EmptyStmt ';'
          '}'
    |}]

let%expect_test "loops" =
  parse
    {xx|void f() {
  while (i < n) i++;
  do { i--; } while (i);
  for (int i = 0; i < n; i++) continue;
  for (i = 0; ; ) break;
  for (;;) ;
  for (T* p = xs; p; p = p.next) { }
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
          WhileStmt
            'while'
            CondHeader
              '('
              EBinary
                EPath
                  Path 'i'
                '<'
                EPath
                  Path 'n'
              ')'
            ExprStmt
              EPostfix
                EPath
                  Path 'i'
                '++'
              ';'
          DoStmt
            'do'
            Block
              '{'
              ExprStmt
                EPostfix
                  EPath
                    Path 'i'
                  '--'
                ';'
              '}'
            'while'
            CondHeader
              '('
              EPath
                Path 'i'
              ')'
            ';'
          ForStmt
            'for'
            ForHeader
              '('
              VarDecl
                Type
                  TyBasic 'int'
                Variable
                  'i'
                  '='
                  ELit '0'
                ';'
              EBinary
                EPath
                  Path 'i'
                '<'
                EPath
                  Path 'n'
              ';'
              ForList
                EPostfix
                  EPath
                    Path 'i'
                  '++'
              ')'
            ContinueStmt 'continue' ';'
          ForStmt
            'for'
            ForHeader
              '('
              ForList
                AssignStmt
                  EPath
                    Path 'i'
                  '='
                  ELit '0'
                ';'
              ';'
              ')'
            BreakStmt 'break' ';'
          ForStmt
            'for'
            ForHeader
              '('
              EmptyStmt ';'
              ';'
              ')'
            EmptyStmt ';'
          ForStmt
            'for'
            ForHeader
              '('
              VarDecl
                Type
                  TyName
                    Path 'T'
                  PointerSuffix '*'
                Variable
                  'p'
                  '='
                  EPath
                    Path 'xs'
                ';'
              EPath
                Path 'p'
              ';'
              ForList
                AssignStmt
                  EPath
                    Path 'p'
                  '='
                  EMember
                    EPath
                      Path 'p'
                    '.'
                    'next'
              ')'
            Block '{' '}'
          '}'
    |}]

let%expect_test "labels, jumps and defer" =
  parse
    {xx|void f() {
  outer: while (1) { break outer; continue outer; break; continue; }
  L: switch (x) { }
  defer free(p);
  defer { close(fd); }
  [[likely]] return;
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
          LabeledStmt
            'outer'
            ':'
            WhileStmt
              'while'
              CondHeader
                '('
                ELit '1'
                ')'
              Block
                '{'
                BreakStmt 'break' 'outer' ';'
                ContinueStmt 'continue' 'outer' ';'
                BreakStmt 'break' ';'
                ContinueStmt 'continue' ';'
                '}'
          LabeledStmt
            'L'
            ':'
            SwitchStmt
              'switch'
              CondHeader
                '('
                EPath
                  Path 'x'
                ')'
              '{'
              '}'
          DeferStmt
            'defer'
            ExprStmt
              ECall
                EPath
                  Path 'free'
                ArgList
                  '('
                  EPath
                    Path 'p'
                  ')'
              ';'
          DeferStmt
            'defer'
            Block
              '{'
              ExprStmt
                ECall
                  EPath
                    Path 'close'
                  ArgList
                    '('
                    EPath
                      Path 'fd'
                    ')'
                ';'
              '}'
          ReturnStmt
            AttrSpec
              '['
              '['
              Attr 'likely'
              ']'
              ']'
            'return'
            ';'
          '}'
    |}]

let%expect_test "switch" =
  parse
    {xx|void f() {
  switch (s) {
    case .circle(r): area = r * r;
    case .rect(*r): r.w = 0; [[fallthrough]];
    case 1: case 2: [[a]] default: int x = 1; break;
  }
  switch (int k = kind(); k) { }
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
          SwitchStmt
            'switch'
            CondHeader
              '('
              EPath
                Path 's'
              ')'
            '{'
            CaseClause
              CaseLabel
                'case'
                CasePattern '.' 'circle' '(' 'r' ')'
                ':'
              AssignStmt
                EPath
                  Path 'area'
                '='
                EBinary
                  EPath
                    Path 'r'
                  '*'
                  EPath
                    Path 'r'
                ';'
            CaseClause
              CaseLabel
                'case'
                CasePattern '.' 'rect' '(' '*' 'r' ')'
                ':'
              AssignStmt
                EMember
                  EPath
                    Path 'r'
                  '.'
                  'w'
                '='
                ELit '0'
                ';'
              AttrDecl
                AttrSpec
                  '['
                  '['
                  Attr 'fallthrough'
                  ']'
                  ']'
                ';'
            CaseClause
              CaseLabel
                'case'
                ELit '1'
                ':'
              CaseLabel
                'case'
                ELit '2'
                ':'
              CaseLabel
                AttrSpec
                  '['
                  '['
                  Attr 'a'
                  ']'
                  ']'
                'default'
                ':'
              VarDecl
                Type
                  TyBasic 'int'
                Variable
                  'x'
                  '='
                  ELit '1'
                ';'
              BreakStmt 'break' ';'
            '}'
          SwitchStmt
            'switch'
            CondHeader
              '('
              VarDecl
                Type
                  TyBasic 'int'
                Variable
                  'k'
                  '='
                  ECall
                    EPath
                      Path 'kind'
                    ArgList '(' ')'
                ';'
              EPath
                Path 'k'
              ')'
            '{'
            '}'
          '}'
    |}]

let%expect_test "a declaration in a while" =
  parse
    {xx|void f() {
  while (int c = next(); c != end) use(c);
  while (T*? p = next()) use(p);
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
          WhileStmt
            'while'
            CondHeader
              '('
              VarDecl
                Type
                  TyBasic 'int'
                Variable
                  'c'
                  '='
                  ECall
                    EPath
                      Path 'next'
                    ArgList '(' ')'
                ';'
              EBinary
                EPath
                  Path 'c'
                '!='
                EPath
                  Path 'end'
              ')'
            ExprStmt
              ECall
                EPath
                  Path 'use'
                ArgList
                  '('
                  EPath
                    Path 'c'
                  ')'
              ';'
          WhileStmt
            'while'
            CondHeader
              '('
              VarDecl
                Type
                  TyName
                    Path 'T'
                  PointerSuffix '*'
                  OptionalSuffix '?'
                Variable
                  'p'
                  '='
                  ECall
                    EPath
                      Path 'next'
                    ArgList '(' ')'
              ')'
            ExprStmt
              ECall
                EPath
                  Path 'use'
                ArgList
                  '('
                  EPath
                    Path 'p'
                  ')'
              ';'
          '}'
    |}];
  errors
    {xx|void f() {
  while (int c = next(), c != end) { }
  while (int c = next();) { }
  while (int c) { }
  while (T x) { }
  do { } while (int c = next(); c != end);
}|xx};
  [%expect
    {|
    t:2:28: error: expected `;`, found `!=`
    t:3:3: error: expected an expression, found `while`
    t:3:25: error: expected an expression, found `)`
    t:4:15: error: declaration in a condition without an initializer
    t:5:12: error: expected `)`, found `x`
    t:6:17: error: expected an expression, found a declaration
    |}]

let%expect_test "what statements reject" =
  parse
    {xx|void f() {
  if (x) int y = 1;
  do { } while (int n = g());
  case 1: g();
  if (x) { default: g(); }
  switch (x) { g(); case 1: h(); }
  out: x = 1;
  goto out;
  [[fallthrough]];
  else g();
  if (int n) { }
  for (int i = 0; i < n) { }
  do g(); (x);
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
          IfStmt
            'if'
            CondHeader
              '('
              EPath
                Path 'x'
              ')'
            VarDecl
              Type
                TyBasic 'int'
              Variable
                'y'
                '='
                ELit '1'
              ';'
          DoStmt
            'do'
            Block '{' '}'
            'while'
            CondHeader
              '('
              VarDecl
                Type
                  TyBasic 'int'
                Variable
                  'n'
                  '='
                  ECall
                    EPath
                      Path 'g'
                    ArgList '(' ')'
              ')'
            ';'
          ErrorTree
            'case'
            ELit '1'
            ':'
            ExprStmt
              ECall
                EPath
                  Path 'g'
                ArgList '(' ')'
              ';'
            IfStmt
              'if'
              CondHeader
                '('
                EPath
                  Path 'x'
                ')'
              Block
                '{'
                ErrorTree
                  'default'
                  ':'
                  ExprStmt
                    ECall
                      EPath
                        Path 'g'
                      ArgList '(' ')'
                    ';'
                '}'
            SwitchStmt
              'switch'
              CondHeader
                '('
                EPath
                  Path 'x'
                ')'
              '{'
              ErrorTree
                ExprStmt
                  ECall
                    EPath
                      Path 'g'
                    ArgList '(' ')'
                  ';'
              CaseClause
                CaseLabel
                  'case'
                  ELit '1'
                  ':'
                ExprStmt
                  ECall
                    EPath
                      Path 'h'
                    ArgList '(' ')'
                  ';'
              '}'
            LabeledStmt
              'out'
              ':'
              AssignStmt
                EPath
                  Path 'x'
                '='
                ELit '1'
                ';'
            ErrorTree 'goto' 'out' ';'
            AttrDecl
              AttrSpec
                '['
                '['
                Attr 'fallthrough'
                ']'
                ']'
              ';'
            ErrorTree
              'else'
              ExprStmt
                ECall
                  EPath
                    Path 'g'
                  ArgList '(' ')'
                ';'
            IfStmt
              'if'
              CondHeader
                '('
                VarDecl
                  Type
                    TyBasic 'int'
                  Variable 'n'
                ')'
              Block '{' '}'
            ForStmt
              'for'
              ForHeader
                '('
                VarDecl
                  Type
                    TyBasic 'int'
                  Variable
                    'i'
                    '='
                    ELit '0'
                  ';'
                EBinary
                  EPath
                    Path 'i'
                  '<'
                  EPath
                    Path 'n'
                ')'
              Block '{' '}'
            DoStmt
              'do'
              ExprStmt
                ECall
                  EPath
                    Path 'g'
                  ArgList '(' ')'
                ';'
              ErrorTree '(' 'x' ')'
              ';'
          '}'
    t:2:10: error: expected a statement, found a declaration
    t:3:17: error: expected an expression, found a declaration
    t:4:3: error: `case` outside of a `switch`
    t:5:12: error: `default` outside of a `switch`
    t:6:16: error: statement before the first label of a `switch`
    t:7:3: error: label on a statement that is not a loop or a `switch`
    t:8:3: error: `goto` is not supported
    t:10:3: error: `else` without an `if`
    t:11:12: error: declaration in a condition without an initializer
    t:12:24: error: expected `;`, found `)`
    t:13:11: error: expected `while`, found `(`
    |}]

let%expect_test "literals" =
  parse
    {xx|auto a = 1, b = 1.5, c = 'x', d = "s" "t", e = true, f = false, g = nullptr, h = c"z";|xx};
  [%expect
    {|
    File
      VarDecl
        'auto'
        Variable
          'a'
          '='
          ELit '1'
        ','
        Variable
          'b'
          '='
          ELit '1.5'
        ','
        Variable
          'c'
          '='
          ELit ''x''
        ','
        Variable
          'd'
          '='
          ELit '"s"' '"t"'
        ','
        Variable
          'e'
          '='
          ELit 'true'
        ','
        Variable
          'f'
          '='
          ELit 'false'
        ','
        Variable
          'g'
          '='
          ELit 'nullptr'
        ','
        Variable
          'h'
          '='
          ELit 'c"z"'
        ';'
    |}]

let%expect_test "operators and precedence" =
  parse
    {xx|auto a = 1 + 2 * 3 - 4 / 5 % 6;
auto b = x << 1 >> 2;
auto c = x < y == y > z;
auto d = x <= y != y >= z;
auto e = a & b ^ c | d && e || f;
auto g = c ? x : d ? y : z;
auto h = -x + !y - ~z + *p + &q;
auto i = ++x + --y;|xx};
  [%expect
    {|
    File
      VarDecl
        'auto'
        Variable
          'a'
          '='
          EBinary
            EBinary
              ELit '1'
              '+'
              EBinary
                ELit '2'
                '*'
                ELit '3'
            '-'
            EBinary
              EBinary
                ELit '4'
                '/'
                ELit '5'
              '%'
              ELit '6'
        ';'
      VarDecl
        'auto'
        Variable
          'b'
          '='
          EBinary
            EBinary
              EPath
                Path 'x'
              '<<'
              ELit '1'
            '>'
            '>'
            ELit '2'
        ';'
      VarDecl
        'auto'
        Variable
          'c'
          '='
          EBinary
            EBinary
              EPath
                Path 'x'
              '<'
              EPath
                Path 'y'
            '=='
            EBinary
              EPath
                Path 'y'
              '>'
              EPath
                Path 'z'
        ';'
      VarDecl
        'auto'
        Variable
          'd'
          '='
          EBinary
            EBinary
              EPath
                Path 'x'
              '<='
              EPath
                Path 'y'
            '!='
            EBinary
              EPath
                Path 'y'
              '>'
              '='
              EPath
                Path 'z'
        ';'
      VarDecl
        'auto'
        Variable
          'e'
          '='
          EBinary
            EBinary
              EBinary
                EBinary
                  EBinary
                    EPath
                      Path 'a'
                    '&'
                    EPath
                      Path 'b'
                  '^'
                  EPath
                    Path 'c'
                '|'
                EPath
                  Path 'd'
              '&&'
              EPath
                Path 'e'
            '||'
            EPath
              Path 'f'
        ';'
      VarDecl
        'auto'
        Variable
          'g'
          '='
          ECond
            EPath
              Path 'c'
            '?'
            EPath
              Path 'x'
            ':'
            ECond
              EPath
                Path 'd'
              '?'
              EPath
                Path 'y'
              ':'
              EPath
                Path 'z'
        ';'
      VarDecl
        'auto'
        Variable
          'h'
          '='
          EBinary
            EBinary
              EBinary
                EBinary
                  EPrefix
                    '-'
                    EPath
                      Path 'x'
                  '+'
                  EPrefix
                    '!'
                    EPath
                      Path 'y'
                '-'
                EPrefix
                  '~'
                  EPath
                    Path 'z'
              '+'
              EPrefix
                '*'
                EPath
                  Path 'p'
            '+'
            EPrefix
              '&'
              EPath
                Path 'q'
        ';'
      VarDecl
        'auto'
        Variable
          'i'
          '='
          EBinary
            EPrefix
              '++'
              EPath
                Path 'x'
            '+'
            EPrefix
              '--'
              EPath
                Path 'y'
        ';'
    |}]

let%expect_test "assignment" =
  parse
    {xx|void f() {
  x = y = 1;
  x += 1; x -= 1; x *= 2; x /= 2; x %= 2;
  x <<= 1; x >>= 1; x &= 1; x ^= 1; x |= 1;
  x >> = 1;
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
          AssignStmt
            EPath
              Path 'x'
            '='
            ErrorTree
              EPath
                Path 'y'
              '='
              ELit '1'
            ';'
          AssignStmt
            EPath
              Path 'x'
            '+='
            ELit '1'
            ';'
          AssignStmt
            EPath
              Path 'x'
            '-='
            ELit '1'
            ';'
          AssignStmt
            EPath
              Path 'x'
            '*='
            ELit '2'
            ';'
          AssignStmt
            EPath
              Path 'x'
            '/='
            ELit '2'
            ';'
          AssignStmt
            EPath
              Path 'x'
            '%='
            ELit '2'
            ';'
          AssignStmt
            EPath
              Path 'x'
            '<<='
            ELit '1'
            ';'
          AssignStmt
            EPath
              Path 'x'
            '>'
            '>'
            '='
            ELit '1'
            ';'
          AssignStmt
            EPath
              Path 'x'
            '&='
            ELit '1'
            ';'
          AssignStmt
            EPath
              Path 'x'
            '^='
            ELit '1'
            ';'
          AssignStmt
            EPath
              Path 'x'
            '|='
            ELit '1'
            ';'
          AssignStmt
            EBinary
              EPath
                Path 'x'
              '>'
              '>'
              ErrorTree
            '='
            ELit '1'
            ';'
          '}'
    t:2:9: error: cannot use an assignment in an expression
    t:5:8: error: expected an expression, found `=`
    |}]

let%expect_test "postfix expressions" =
  parse
    {xx|auto a = f(1, g(2))[3].x!.y++;
auto b = (x)--;
auto c = m::f(x);
auto d = alloc::<int, auto>(a);
auto e = xs[i][j];|xx};
  [%expect
    {|
    File
      VarDecl
        'auto'
        Variable
          'a'
          '='
          EPostfix
            EMember
              EPostfix
                EMember
                  EIndex
                    ECall
                      EPath
                        Path 'f'
                      ArgList
                        '('
                        ELit '1'
                        ','
                        ECall
                          EPath
                            Path 'g'
                          ArgList
                            '('
                            ELit '2'
                            ')'
                        ')'
                    '['
                    ELit '3'
                    ']'
                  '.'
                  'x'
                '!'
              '.'
              'y'
            '++'
        ';'
      VarDecl
        'auto'
        Variable
          'b'
          '='
          EPostfix
            EParen
              '('
              EPath
                Path 'x'
              ')'
            '--'
        ';'
      VarDecl
        'auto'
        Variable
          'c'
          '='
          ECall
            EPath
              Path 'm' '::' 'f'
            ArgList
              '('
              EPath
                Path 'x'
              ')'
        ';'
      VarDecl
        'auto'
        Variable
          'd'
          '='
          ECall
            EPath
              Path 'alloc'
              '::'
              TypeArgs
                '<'
                Type
                  TyBasic 'int'
                ','
                AutoArg 'auto'
                '>'
            ArgList
              '('
              EPath
                Path 'a'
              ')'
        ';'
      VarDecl
        'auto'
        Variable
          'e'
          '='
          EIndex
            EIndex
              EPath
                Path 'xs'
              '['
              EPath
                Path 'i'
              ']'
            '['
            EPath
              Path 'j'
            ']'
        ';'
    |}]

let%expect_test "braced initializers" =
  parse
    {xx|auto a = {};
P p = { 1, 2, };
P q = { .x = 1, .y.z = 2, [0] = 3, [1].w = { 4 } };
auto r = f({ 1 }, { .a = b });|xx};
  [%expect
    {|
    File
      VarDecl
        'auto'
        Variable
          'a'
          '='
          EBraced '{' '}'
        ';'
      VarDecl
        Type
          TyName
            Path 'P'
        Variable
          'p'
          '='
          EBraced
            '{'
            InitItem
              ELit '1'
            ','
            InitItem
              ELit '2'
            ','
            '}'
        ';'
      VarDecl
        Type
          TyName
            Path 'P'
        Variable
          'q'
          '='
          EBraced
            '{'
            InitItem
              Designator '.' 'x'
              '='
              ELit '1'
            ','
            InitItem
              Designator '.' 'y'
              Designator '.' 'z'
              '='
              ELit '2'
            ','
            InitItem
              Designator
                '['
                ELit '0'
                ']'
              '='
              ELit '3'
            ','
            InitItem
              Designator
                '['
                ELit '1'
                ']'
              Designator '.' 'w'
              '='
              EBraced
                '{'
                InitItem
                  ELit '4'
                '}'
            '}'
        ';'
      VarDecl
        'auto'
        Variable
          'r'
          '='
          ECall
            EPath
              Path 'f'
            ArgList
              '('
              EBraced
                '{'
                InitItem
                  ELit '1'
                '}'
              ','
              EBraced
                '{'
                InitItem
                  Designator '.' 'a'
                  '='
                  EPath
                    Path 'b'
                '}'
              ')'
        ';'
    |}]

let%expect_test "sizeof and alignof" =
  parse
    {xx|auto a = sizeof(int*);
auto b = sizeof(x);
auto c = sizeof x + 1;
auto d = sizeof (x)[0];
auto e = sizeof(a + b) * 2;
auto f = sizeof (T){ 0 }.m;
auto g = sizeof sizeof(x);
auto h = alignof(T[4]) + alignof(struct { int a; });|xx};
  [%expect
    {|
    File
      VarDecl
        'auto'
        Variable
          'a'
          '='
          ESizeof
            'sizeof'
            '('
            Type
              TyBasic 'int'
              PointerSuffix '*'
            ')'
        ';'
      VarDecl
        'auto'
        Variable
          'b'
          '='
          ESizeof
            'sizeof'
            '('
            TypeOrExpr
              Path 'x'
            ')'
        ';'
      VarDecl
        'auto'
        Variable
          'c'
          '='
          EBinary
            ESizeof
              'sizeof'
              EPath
                Path 'x'
            '+'
            ELit '1'
        ';'
      VarDecl
        'auto'
        Variable
          'd'
          '='
          ESizeof
            'sizeof'
            EIndex
              EParen
                '('
                EPath
                  Path 'x'
                ')'
              '['
              ELit '0'
              ']'
        ';'
      VarDecl
        'auto'
        Variable
          'e'
          '='
          EBinary
            ESizeof
              'sizeof'
              '('
              EBinary
                EPath
                  Path 'a'
                '+'
                EPath
                  Path 'b'
              ')'
            '*'
            ELit '2'
        ';'
      VarDecl
        'auto'
        Variable
          'f'
          '='
          ESizeof
            'sizeof'
            EMember
              ECompound
                '('
                TypeOrExpr
                  Path 'T'
                ')'
                EBraced
                  '{'
                  InitItem
                    ELit '0'
                  '}'
              '.'
              'm'
        ';'
      VarDecl
        'auto'
        Variable
          'g'
          '='
          ESizeof
            'sizeof'
            ESizeof
              'sizeof'
              '('
              TypeOrExpr
                Path 'x'
              ')'
        ';'
      VarDecl
        'auto'
        Variable
          'h'
          '='
          EBinary
            EAlignof
              'alignof'
              '('
              TypeOrExpr
                Path 'T'
                NeutralIndex
                  '['
                  ELit '4'
                  ']'
              ')'
            '+'
            EAlignof
              'alignof'
              '('
              Type
                TyStruct
                  'struct'
                  MemberList
                    '{'
                    Member
                      Type
                        TyBasic 'int'
                      MemberDeclarator 'a'
                      ';'
                    '}'
              ')'
        ';'
    |}]

let%expect_test "an operand that is a type or an expression" =
  parse
    {xx|auto a = sizeof(m::x[2](y, z(w))[3]);
auto b = sizeof(f());
auto c = sizeof(f(int));
auto d = sizeof(f(T x));
auto e = sizeof(f(1));
auto f = sizeof(f(a + 1));
auto g = sizeof(f(T*));|xx};
  [%expect
    {|
    File
      VarDecl
        'auto'
        Variable
          'a'
          '='
          ESizeof
            'sizeof'
            '('
            TypeOrExpr
              Path 'm' '::' 'x'
              NeutralIndex
                '['
                ELit '2'
                ']'
              NeutralArgs
                '('
                TypeOrExpr
                  Path 'y'
                ','
                TypeOrExpr
                  Path 'z'
                  NeutralArgs
                    '('
                    TypeOrExpr
                      Path 'w'
                    ')'
                ')'
              NeutralIndex
                '['
                ELit '3'
                ']'
            ')'
        ';'
      VarDecl
        'auto'
        Variable
          'b'
          '='
          ESizeof
            'sizeof'
            '('
            TypeOrExpr
              Path 'f'
              NeutralArgs '(' ')'
            ')'
        ';'
      VarDecl
        'auto'
        Variable
          'c'
          '='
          ESizeof
            'sizeof'
            '('
            Type
              TyName
                Path 'f'
              FnSuffix
                '('
                Param
                  Type
                    TyBasic 'int'
                ')'
            ')'
        ';'
      VarDecl
        'auto'
        Variable
          'd'
          '='
          ESizeof
            'sizeof'
            '('
            Type
              TyName
                Path 'f'
              FnSuffix
                '('
                Param
                  Type
                    TyName
                      Path 'T'
                  'x'
                ')'
            ')'
        ';'
      VarDecl
        'auto'
        Variable
          'e'
          '='
          ESizeof
            'sizeof'
            '('
            ECall
              EPath
                Path 'f'
              ArgList
                '('
                ELit '1'
                ')'
            ')'
        ';'
      VarDecl
        'auto'
        Variable
          'f'
          '='
          ESizeof
            'sizeof'
            '('
            ECall
              EPath
                Path 'f'
              ArgList
                '('
                EBinary
                  EPath
                    Path 'a'
                  '+'
                  ELit '1'
                ')'
            ')'
        ';'
      VarDecl
        'auto'
        Variable
          'g'
          '='
          ESizeof
            'sizeof'
            '('
            Type
              TyName
                Path 'f'
              FnSuffix
                '('
                Param
                  Type
                    TyName
                      Path 'T'
                    PointerSuffix '*'
                ')'
            ')'
        ';'
    |}]

let%expect_test "slicing" =
  parse
    {xx|auto a = xs[1..n];
auto b = xs[..n];
auto c = xs[f(1)..];
auto d = xs[..][0];
auto e = xs[c ? 1 : 2..n + 1];|xx};
  [%expect
    {|
    File
      VarDecl
        'auto'
        Variable
          'a'
          '='
          ESlice
            EPath
              Path 'xs'
            '['
            ELit '1'
            '..'
            EPath
              Path 'n'
            ']'
        ';'
      VarDecl
        'auto'
        Variable
          'b'
          '='
          ESlice
            EPath
              Path 'xs'
            '['
            '..'
            EPath
              Path 'n'
            ']'
        ';'
      VarDecl
        'auto'
        Variable
          'c'
          '='
          ESlice
            EPath
              Path 'xs'
            '['
            ECall
              EPath
                Path 'f'
              ArgList
                '('
                ELit '1'
                ')'
            '..'
            ']'
        ';'
      VarDecl
        'auto'
        Variable
          'd'
          '='
          EIndex
            ESlice
              EPath
                Path 'xs'
              '['
              '..'
              ']'
            '['
            ELit '0'
            ']'
        ';'
      VarDecl
        'auto'
        Variable
          'e'
          '='
          ESlice
            EPath
              Path 'xs'
            '['
            ECond
              EPath
                Path 'c'
              '?'
              ELit '1'
              ':'
              ELit '2'
            '..'
            EBinary
              EPath
                Path 'n'
              '+'
              ELit '1'
            ']'
        ';'
    |}]

let%expect_test "compound literals" =
  parse
    {xx|auto a = (Point){ .x = 1 };
auto b = (int[]){ 1, 2 };
auto c = (T[2]){ 1, 2 }[0];
auto d = (struct { int x; }){ 1 }.x;
auto e = (x) + (y)(z) - (w)[0];
auto f = (m::Vec<int>){};
auto g = &(f(x)){};|xx};
  [%expect
    {|
    File
      VarDecl
        'auto'
        Variable
          'a'
          '='
          ECompound
            '('
            TypeOrExpr
              Path 'Point'
            ')'
            EBraced
              '{'
              InitItem
                Designator '.' 'x'
                '='
                ELit '1'
              '}'
        ';'
      VarDecl
        'auto'
        Variable
          'b'
          '='
          ECompound
            '('
            Type
              TyBasic 'int'
              ArraySuffix '[' ']'
            ')'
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
        'auto'
        Variable
          'c'
          '='
          EIndex
            ECompound
              '('
              TypeOrExpr
                Path 'T'
                NeutralIndex
                  '['
                  ELit '2'
                  ']'
              ')'
              EBraced
                '{'
                InitItem
                  ELit '1'
                ','
                InitItem
                  ELit '2'
                '}'
            '['
            ELit '0'
            ']'
        ';'
      VarDecl
        'auto'
        Variable
          'd'
          '='
          EMember
            ECompound
              '('
              Type
                TyStruct
                  'struct'
                  MemberList
                    '{'
                    Member
                      Type
                        TyBasic 'int'
                      MemberDeclarator 'x'
                      ';'
                    '}'
              ')'
              EBraced
                '{'
                InitItem
                  ELit '1'
                '}'
            '.'
            'x'
        ';'
      VarDecl
        'auto'
        Variable
          'e'
          '='
          EBinary
            EBinary
              EParen
                '('
                EPath
                  Path 'x'
                ')'
              '+'
              ECall
                EParen
                  '('
                  EPath
                    Path 'y'
                  ')'
                ArgList
                  '('
                  EPath
                    Path 'z'
                  ')'
            '-'
            EIndex
              EParen
                '('
                EPath
                  Path 'w'
                ')'
              '['
              ELit '0'
              ']'
        ';'
      VarDecl
        'auto'
        Variable
          'f'
          '='
          ECompound
            '('
            Type
              TyName
                Path 'm' '::' 'Vec'
                TypeArgs
                  '<'
                  Type
                    TyBasic 'int'
                  '>'
            ')'
            EBraced '{' '}'
        ';'
      VarDecl
        'auto'
        Variable
          'g'
          '='
          EPrefix
            '&'
            ECompound
              '('
              TypeOrExpr
                Path 'f'
                NeutralArgs
                  '('
                  TypeOrExpr
                    Path 'x'
                  ')'
              ')'
              EBraced '{' '}'
        ';'
    |}]

let%expect_test "what expressions reject" =
  parse
    {xx|auto a = "a" u8"b" "c";
auto b = 1..2;
auto c = sizeof int;
auto d = alignof(1 + 2);
auto e = alignof x;
auto f = (int*) + 1;|xx};
  [%expect
    {|
    File
      VarDecl
        'auto'
        Variable
          'a'
          '='
          ELit '"a"' 'u8"b"' '"c"'
        ';'
      VarDecl
        'auto'
        Variable
          'b'
          '='
          ErrorTree
            ELit '1'
            '..'
            ELit '2'
        ';'
      VarDecl
        'auto'
        Variable
          'c'
          '='
          ESizeof
            'sizeof'
            Type
              TyBasic 'int'
        ';'
      VarDecl
        'auto'
        Variable
          'd'
          '='
          EAlignof
            'alignof'
            '('
            EBinary
              ELit '1'
              '+'
              ELit '2'
            ')'
        ';'
      VarDecl
        'auto'
        Variable
          'e'
          '='
          EAlignof
            'alignof'
            TypeOrExpr
              Path 'x'
        ';'
      VarDecl
        'auto'
        Variable
          'f'
          '='
          ECast
            '('
            Type
              TyBasic 'int'
              PointerSuffix '*'
            ')'
            EPrefix
              '+'
              ELit '1'
        ';'
    t:1:14: error: cannot concatenate string literals with different prefixes
    t:2:11: error: `..` outside of a slicing expression
    t:3:17: error: missing parentheses around the type in `sizeof`
    t:4:18: error: expected a type in `alignof`, found an expression
    t:5:18: error: expected `(`, found `x`
    |}]

let%expect_test "macro invocations" =
  parse
    {xx|#error "unsupported";
[[a]] #check(int, x);
auto a = #to_enum(long, n) + #line;
auto b = #embed "logo" "png";
void f() { #warning "todo"; log(#file, #func)[#idx()]; }|xx};
  [%expect
    {|
    File
      MacroDecl
        EMacro
          '#error'
          ELit '"unsupported"'
        ';'
      MacroDecl
        AttrSpec
          '['
          '['
          Attr 'a'
          ']'
          ']'
        EMacro
          '#check'
          MacroArgs
            '('
            Type
              TyBasic 'int'
            ','
            TypeOrExpr
              Path 'x'
            ')'
        ';'
      VarDecl
        'auto'
        Variable
          'a'
          '='
          EBinary
            EMacro
              '#to_enum'
              MacroArgs
                '('
                Type
                  TyBasic 'long'
                ','
                TypeOrExpr
                  Path 'n'
                ')'
            '+'
            EMacro '#line'
        ';'
      VarDecl
        'auto'
        Variable
          'b'
          '='
          EMacro
            '#embed'
            ELit '"logo"' '"png"'
        ';'
      FnDecl
        Type
          TyBasic 'void'
        'f'
        ParamList '(' ')'
        Block
          '{'
          ExprStmt
            EMacro
              '#warning'
              ELit '"todo"'
            ';'
          ExprStmt
            EIndex
              ECall
                EPath
                  Path 'log'
                ArgList
                  '('
                  EMacro '#file'
                  ','
                  EMacro '#func'
                  ')'
              '['
              EMacro
                '#idx'
                MacroArgs '(' ')'
              ']'
            ';'
          '}'
    |}]

let%expect_test "preprocessor directives" =
  parse
    {xx|#ifndef GUARD_H
#define GUARD_H 1
#pragma once
struct {
#ifdef X
  int a;
#else
  int b;
#endif
} s;
#line 10 "f.c"
int f() {
#if defined(A) && B
  return #line;
#elif C
  return #undef + 1;
#endif
}
#undef GUARD_H
#endif|xx};
  [%expect
    {|
    File
      ErrorTree '#ifndef' 'GUARD_H'
      ErrorTree '#define' 'GUARD_H' '1'
      ErrorTree '#pragma' 'once'
      VarDecl
        Type
          TyStruct
            'struct'
            MemberList
              '{'
              ErrorTree '#ifdef' 'X'
              Member
                Type
                  TyBasic 'int'
                MemberDeclarator 'a'
                ';'
              ErrorTree '#else'
              Member
                Type
                  TyBasic 'int'
                MemberDeclarator 'b'
                ';'
              ErrorTree '#endif'
              '}'
        Variable 's'
        ';'
      ErrorTree '#line' '10' '"f.c"'
      FnDecl
        Type
          TyBasic 'int'
        'f'
        ParamList '(' ')'
        Block
          '{'
          ErrorTree '#if' 'defined' '(' 'A' ')' '&&' 'B'
          ReturnStmt
            'return'
            EMacro '#line'
            ';'
          ErrorTree '#elif' 'C'
          ReturnStmt
            'return'
            ErrorTree '#undef' '+' '1'
            ';'
          ErrorTree '#endif'
          '}'
      ErrorTree '#undef' 'GUARD_H'
      ErrorTree '#endif'
    t:1:1: error: preprocessor directive `#ifndef` is not supported
    t:2:1: error: preprocessor directive `#define` is not supported
    t:3:1: error: preprocessor directive `#pragma` is not supported
    t:5:1: error: preprocessor directive `#ifdef` is not supported
    t:7:1: error: preprocessor directive `#else` is not supported
    t:9:1: error: preprocessor directive `#endif` is not supported
    t:11:1: error: preprocessor directive `#line` is not supported
    t:13:1: error: preprocessor directive `#if` is not supported
    t:15:1: error: preprocessor directive `#elif` is not supported
    t:16:10: error: preprocessor directive `#undef` is not supported
    t:17:1: error: preprocessor directive `#endif` is not supported
    t:19:1: error: preprocessor directive `#undef` is not supported
    t:20:1: error: preprocessor directive `#endif` is not supported
    |}]

let%expect_test "C spellings that name their replacement" =
  parse
    {xx|typedef unsigned long word;
typedef struct node { int v; } node_t;
void f() {
  p->x = (int)y + (T)z + (T*)q;
  c = (d, e);
  for (i = 0, j = 0; ; i++, j++) { }
  n = max<int>(a, b);
  typedef int local;
}|xx};
  [%expect
    {|
    File
      ErrorTree 'typedef' 'unsigned' 'long' 'word' ';'
      ErrorTree 'typedef' 'struct' 'node' '{' 'int' 'v' ';' '}' 'node_t' ';'
      FnDecl
        Type
          TyBasic 'void'
        'f'
        ParamList '(' ')'
        Block
          '{'
          AssignStmt
            EMember
              EPath
                Path 'p'
              '->'
              'x'
            '='
            EBinary
              EBinary
                ECast
                  '('
                  Type
                    TyBasic 'int'
                  ')'
                  EPath
                    Path 'y'
                '+'
                ECast
                  '('
                  TypeOrExpr
                    Path 'T'
                  ')'
                  EPath
                    Path 'z'
              '+'
              ECast
                '('
                Type
                  TyName
                    Path 'T'
                  PointerSuffix '*'
                ')'
                EPath
                  Path 'q'
            ';'
          AssignStmt
            EPath
              Path 'c'
            '='
            EParen
              '('
              ErrorTree
                EPath
                  Path 'd'
                ','
                EPath
                  Path 'e'
              ')'
            ';'
          ForStmt
            'for'
            ForHeader
              '('
              ForList
                AssignStmt
                  EPath
                    Path 'i'
                  '='
                  ELit '0'
                ','
                AssignStmt
                  EPath
                    Path 'j'
                  '='
                  ELit '0'
                ';'
              ';'
              ForList
                EPostfix
                  EPath
                    Path 'i'
                  '++'
                ','
                EPostfix
                  EPath
                    Path 'j'
                  '++'
              ')'
            Block '{' '}'
          AssignStmt
            EPath
              Path 'n'
            '='
            ECall
              ErrorTree
                EPath
                  Path 'max'
                TypeArgs
                  '<'
                  Type
                    TyBasic 'int'
                  '>'
              ArgList
                '('
                EPath
                  Path 'a'
                ','
                EPath
                  Path 'b'
                ')'
            ';'
          ErrorTree 'typedef' 'int' 'local' ';'
          '}'
    t:1:1: error: `typedef` is not supported
    t:2:1: error: `typedef` is not supported
    t:4:4: error: invalid operator `->`
    t:5:9: error: invalid operator `,`
    t:7:10: error: type arguments without `::`
    t:8:3: error: `typedef` is not supported
    |}]

let%expect_test "parentheses that are not casts" =
  parse
    {xx|auto a = (x)(y) + (a) - b + (a) * b + (a)[0] + (a).b + (a)++;
auto b = (T)x;
auto c = (T)1 + (T)"s" + (m::T)!x + (f(x))~y;|xx};
  [%expect
    {|
    File
      VarDecl
        'auto'
        Variable
          'a'
          '='
          EBinary
            EBinary
              EBinary
                EBinary
                  EBinary
                    EBinary
                      ECall
                        EParen
                          '('
                          EPath
                            Path 'x'
                          ')'
                        ArgList
                          '('
                          EPath
                            Path 'y'
                          ')'
                      '+'
                      EParen
                        '('
                        EPath
                          Path 'a'
                        ')'
                    '-'
                    EPath
                      Path 'b'
                  '+'
                  EBinary
                    EParen
                      '('
                      EPath
                        Path 'a'
                      ')'
                    '*'
                    EPath
                      Path 'b'
                '+'
                EIndex
                  EParen
                    '('
                    EPath
                      Path 'a'
                    ')'
                  '['
                  ELit '0'
                  ']'
              '+'
              EMember
                EParen
                  '('
                  EPath
                    Path 'a'
                  ')'
                '.'
                'b'
            '+'
            EPostfix
              EParen
                '('
                EPath
                  Path 'a'
                ')'
              '++'
        ';'
      VarDecl
        'auto'
        Variable
          'b'
          '='
          ECast
            '('
            TypeOrExpr
              Path 'T'
            ')'
            EPath
              Path 'x'
        ';'
      VarDecl
        'auto'
        Variable
          'c'
          '='
          EBinary
            EBinary
              EBinary
                ECast
                  '('
                  TypeOrExpr
                    Path 'T'
                  ')'
                  ELit '1'
                '+'
                ECast
                  '('
                  TypeOrExpr
                    Path 'T'
                  ')'
                  ELit '"s"'
              '+'
              ECast
                '('
                TypeOrExpr
                  Path 'm' '::' 'T'
                ')'
                EPrefix
                  '!'
                  EPath
                    Path 'x'
            '+'
            ECast
              '('
              TypeOrExpr
                Path 'f'
                NeutralArgs
                  '('
                  TypeOrExpr
                    Path 'x'
                  ')'
              ')'
              EPrefix
                '~'
                EPath
                  Path 'y'
        ';'
    |}]

let%expect_test "greater-than tokens are joined in expressions only" =
  parse
    {xx|Vec<Vec<int>> a = x >> 1;
bool b = x >= 1;
bool c = x > = 1;
bool d = x > > 1;|xx};
  [%expect
    {|
    File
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
        Variable
          'a'
          '='
          EBinary
            EPath
              Path 'x'
            '>'
            '>'
            ELit '1'
        ';'
      VarDecl
        Type
          TyBasic 'bool'
        Variable
          'b'
          '='
          EBinary
            EPath
              Path 'x'
            '>'
            '='
            ELit '1'
        ';'
      VarDecl
        Type
          TyBasic 'bool'
        Variable
          'c'
          '='
          ErrorTree
            EBinary
              EPath
                Path 'x'
              '>'
              ErrorTree
            '='
            ELit '1'
        ';'
      VarDecl
        Type
          TyBasic 'bool'
        Variable
          'd'
          '='
          EBinary
            EBinary
              EPath
                Path 'x'
              '>'
              ErrorTree
            '>'
            ELit '1'
        ';'
    t:3:14: error: expected an expression, found `=`
    t:4:14: error: expected an expression, found `>`
    |}]

let%expect_test "not supported yet" =
  parse
    {xx|_Atomic int a;
_Atomic(int) b;
_BitInt(7) c;
int d = _Generic(x, int: 1);
int f(int n, ...);|xx};
  [%expect
    {|
    File
      VarDecl
        Type
          ErrorTree '_Atomic'
          TyBasic 'int'
        Variable 'a'
        ';'
      VarDecl
        Type
          ErrorTree '_Atomic' '(' 'int' ')'
        Variable 'b'
        ';'
      VarDecl
        Type
          TyBasic
            ErrorTree '_BitInt' '(' '7' ')'
        Variable 'c'
        ';'
      VarDecl
        Type
          TyBasic 'int'
        Variable
          'd'
          '='
          ErrorTree '_Generic' '(' 'x' ',' 'int' ':' '1' ')'
        ';'
      FnDecl
        Type
          TyBasic 'int'
        'f'
        ParamList
          '('
          Param
            Type
              TyBasic 'int'
            'n'
          ','
          Variadic '...'
          ')'
        ';'
    t:1:1: error: `_Atomic` is not supported yet
    t:2:1: error: `_Atomic` is not supported yet
    t:3:1: error: `_BitInt` is not supported yet
    t:4:9: error: `_Generic` is not supported yet
    t:5:14: error: a function with `...` cannot be declared yet
    |}]

let%expect_test
    "only the length is read after a C array bracket that is not closed" =
  parse "void f() { int a[4 = { 1 }; int b[2][3; } int c[4";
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
              TyBasic 'int'
            Variable
              'a'
              ErrorTree
                '['
                ELit '4'
              '='
              EBraced
                '{'
                InitItem
                  ELit '1'
                '}'
            ';'
          VarDecl
            Type
              TyBasic 'int'
            Variable
              'b'
              ErrorTree
                '['
                '2'
                ']'
                '['
                ELit '3'
            ';'
          '}'
      VarDecl
        Type
          TyBasic 'int'
        Variable
          'c'
          ErrorTree
            '['
            ELit '4'
    t:1:20: error: expected `]`, found `=`
    t:1:39: error: expected `]`, found `;`
    t:1:50: error: expected `]`, found the end of the file
    |}]

let%expect_test "C declarators are reported" =
  parse
    {xx|char buf[4096];
int (*fp)(int);
int *p, *q;
int m[3][4] = { 0 };
void f(int xs[], char (*g)(void));
type T = struct { int a[2]; int (*cb)(); };|xx};
  [%expect
    {|
    File
      VarDecl
        Type
          TyBasic 'char'
        Variable
          'buf'
          ErrorTree '[' '4096' ']'
        ';'
      VarDecl
        Type
          TyBasic 'int'
        Variable
          ErrorTree '(' '*' 'fp' ')' '(' 'int' ')'
        ';'
      VarDecl
        Type
          TyBasic 'int'
          PointerSuffix '*'
        Variable 'p'
        ','
        Variable
          ErrorTree '*'
          'q'
        ';'
      VarDecl
        Type
          TyBasic 'int'
        Variable
          'm'
          ErrorTree '[' '3' ']' '[' '4' ']'
          '='
          EBraced
            '{'
            InitItem
              ELit '0'
            '}'
        ';'
      FnDecl
        Type
          TyBasic 'void'
        'f'
        ParamList
          '('
          Param
            Type
              TyBasic 'int'
            'xs'
            ErrorTree '[' ']'
          ','
          Param
            Type
              TyBasic 'char'
            ErrorTree '(' '*' 'g' ')' '(' 'void' ')'
          ')'
        ';'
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
                  TyBasic 'int'
                MemberDeclarator
                  'a'
                  ErrorTree '[' '2' ']'
                ';'
              Member
                Type
                  TyBasic 'int'
                MemberDeclarator
                  ErrorTree '(' '*' 'cb' ')' '(' ')'
                ';'
              '}'
        ';'
    t:1:9: error: C declarator syntax is not supported
    t:2:5: error: C declarator syntax is not supported
    t:3:9: error: C declarator syntax is not supported
    t:4:6: error: C declarator syntax is not supported
    t:5:14: error: C declarator syntax is not supported
    t:5:23: error: C declarator syntax is not supported
    t:6:24: error: C declarator syntax is not supported
    t:6:33: error: C declarator syntax is not supported
    |}]

let%expect_test "tags in native code are reported" =
  parse
    {xx|struct stat a;
struct point { int x; } b;
enum color { red } c;
struct m::s { int x; } d;
enum union u { int a; } e;|xx};
  [%expect
    {|
    File
      VarDecl
        Type
          TyTag 'struct' 'stat'
        Variable 'a'
        ';'
      VarDecl
        Type
          TyStruct
            'struct'
            'point'
            MemberList
              '{'
              Member
                Type
                  TyBasic 'int'
                MemberDeclarator 'x'
                ';'
              '}'
        Variable 'b'
        ';'
      VarDecl
        Type
          TyEnum
            'enum'
            'color'
            EnumeratorList
              '{'
              Enumerator 'red'
              '}'
        Variable 'c'
        ';'
      VarDecl
        Type
          TyTag
            'struct'
            Path 'm' '::' 's'
            ErrorTree '{' 'int' 'x' ';' '}'
        Variable 'd'
        ';'
      VarDecl
        Type
          TyEnumUnion
            'enum'
            'union'
            'u'
            MemberList
              '{'
              Member
                Type
                  TyBasic 'int'
                MemberDeclarator 'a'
                ';'
              '}'
        Variable 'e'
        ';'
    t:1:8: error: tag without the module of its C header
    t:2:8: error: `struct` with a body cannot have a tag
    t:3:6: error: `enum` with a body cannot have a tag
    t:4:13: error: a tag from a C header cannot have a body
    t:5:12: error: `enum union` with a body cannot have a tag
    |}]

let%expect_test "recovery at file level" =
  parse
    {xx|int x = ;
) junk here;
int y = 2
int z = 3;
}
type = int;
type N int;
int f(int a int b);
int g(int a, ;
int ok;|xx};
  [%expect
    {|
    File
      VarDecl
        Type
          TyBasic 'int'
        Variable
          'x'
          '='
          ErrorTree
        ';'
      ErrorTree ')' 'junk' 'here' ';'
      VarDecl
        Type
          TyBasic 'int'
        Variable
          'y'
          '='
          ELit '2'
      VarDecl
        Type
          TyBasic 'int'
        Variable
          'z'
          '='
          ELit '3'
        ';'
      ErrorTree '}'
      TypeDef
        'type'
        '='
        Type
          TyBasic 'int'
        ';'
      TypeDef
        'type'
        'N'
        Type
          TyBasic 'int'
        ';'
      FnDecl
        Type
          TyBasic 'int'
        'f'
        ParamList
          '('
          Param
            Type
              TyBasic 'int'
            'a'
          ErrorTree 'int' 'b'
          ')'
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
        ';'
      VarDecl
        Type
          TyBasic 'int'
        Variable 'ok'
        ';'
    t:1:9: error: expected an expression, found `;`
    t:2:1: error: expected a declaration, found `)`
    t:3:10: error: expected `;`, found `int`
    t:5:1: error: expected a declaration, found `}`
    t:6:6: error: expected a type name, found `=`
    t:7:8: error: expected `=`, found `int`
    t:8:13: error: expected `,` or `)`, found `int`
    t:9:14: error: expected `)`, found `;`
    |}]

let%expect_test "recovery in a block" =
  parse
    {xx|void f() {
  int x = (1;
  return 2
  int y;
  ) ;
  x = ;
}
int ok;|xx};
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
              TyBasic 'int'
            Variable
              'x'
              '='
              EParen
                '('
                ELit '1'
            ';'
          ReturnStmt
            'return'
            ELit '2'
          VarDecl
            Type
              TyBasic 'int'
            Variable 'y'
            ';'
          ErrorTree ')' ';'
          AssignStmt
            EPath
              Path 'x'
            '='
            ErrorTree
            ';'
          '}'
      VarDecl
        Type
          TyBasic 'int'
        Variable 'ok'
        ';'
    t:2:13: error: expected `)`, found `;`
    t:3:11: error: expected `;`, found `int`
    t:5:3: error: expected a statement, found `)`
    t:6:7: error: expected an expression, found `;`
    |}]

let%expect_test "recovery in types" =
  parse
    {xx|Vec<int v;
Vec<int,> w;
struct { int x int y; } s;
struct { int; float } t;
enum { a b, 3, c } e;
int[3 x;
int(int y;
typeof z;
int[3] const [4] q;
int(...)* r;
int(int, ..., int)* u;|xx};
  [%expect
    {|
    File
      VarDecl
        Type
          TyName
            Path 'Vec'
            TypeArgs
              '<'
              Type
                TyBasic 'int'
        Variable 'v'
        ';'
      VarDecl
        Type
          TyName
            Path 'Vec'
            TypeArgs
              '<'
              Type
                TyBasic 'int'
              ','
              '>'
        Variable 'w'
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
                MemberDeclarator 'x'
                ErrorTree 'int' 'y'
                ';'
              '}'
        Variable 's'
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
                MemberDeclarator
                ';'
              Member
                Type
                  TyBasic 'float'
                MemberDeclarator
              '}'
        Variable 't'
        ';'
      VarDecl
        Type
          TyEnum
            'enum'
            EnumeratorList
              '{'
              Enumerator 'a'
              ErrorTree 'b'
              ','
              ErrorTree '3'
              ','
              Enumerator 'c'
              '}'
        Variable 'e'
        ';'
      VarDecl
        Type
          TyBasic 'int'
          ArraySuffix
            '['
            ELit '3'
        Variable 'x'
        ';'
      VarDecl
        Type
          TyBasic 'int'
          FnSuffix
            '('
            Param
              Type
                TyBasic 'int'
              'y'
        Variable
        ';'
      VarDecl
        Type
          TyTypeof
            'typeof'
            TypeOrExpr
              Path 'z'
        Variable
        ';'
      VarDecl
        Type
          TyBasic 'int'
          ArraySuffix
            '['
            ELit '3'
            ']'
          'const'
          ArraySuffix
            '['
            ELit '4'
            ']'
        Variable 'q'
        ';'
      VarDecl
        Type
          TyBasic 'int'
          FnSuffix
            '('
            Variadic '...'
            ')'
          PointerSuffix '*'
        Variable 'r'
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
            Variadic '...'
            ','
            Param
              Type
                TyBasic 'int'
            ')'
          PointerSuffix '*'
        Variable 'u'
        ';'
    t:1:9: error: expected `,` or `>`, found `v`
    t:2:9: error: expected a type argument, found `>`
    t:3:16: error: expected `;`, found `int`
    t:4:13: error: expected a member name, found `;`
    t:4:21: error: expected a member name, found `}`
    t:5:10: error: expected `,` or `}`, found `b`
    t:5:13: error: expected an enumerator, found `3`
    t:6:7: error: expected `]`, found `x`
    t:7:10: error: expected `,` or `)`, found `;`
    t:8:8: error: expected `(`, found `z`
    t:8:9: error: expected a variable name, found `;`
    t:9:14: error: a qualifier between two bracket suffixes is not supported
    t:10:5: error: `...` without a parameter before it
    t:11:13: error: `...` must be the last parameter
    |}]

let%expect_test "keywords in place of names" =
  parse
    {xx|int return = 1;
type struct = int;
int f(int case);
type T = struct { int if; };
type E = enum { for };
T g<int>(T x);|xx};
  [%expect
    {|
    File
      VarDecl
        Type
          TyBasic 'int'
        Variable
          ErrorTree 'return'
          '='
          ELit '1'
        ';'
      TypeDef
        'type'
        ErrorTree 'struct'
        '='
        Type
          TyBasic 'int'
        ';'
      FnDecl
        Type
          TyBasic 'int'
        'f'
        ParamList
          '('
          Param
            Type
              TyBasic 'int'
            ErrorTree 'case'
          ')'
        ';'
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
                  TyBasic 'int'
                MemberDeclarator
                  ErrorTree 'if'
                ';'
              '}'
        ';'
      TypeDef
        'type'
        'E'
        '='
        Type
          TyEnum
            'enum'
            EnumeratorList
              '{'
              ErrorTree 'for'
              '}'
        ';'
      FnDecl
        Type
          TyName
            Path 'T'
        'g'
        TypeParams
          '<'
          ErrorTree 'int'
          '>'
        ParamList
          '('
          Param
            Type
              TyName
                Path 'T'
            'x'
          ')'
        ';'
    t:1:5: error: expected a name, found `return`
    t:2:6: error: expected a name, found `struct`
    t:3:11: error: expected a name, found `case`
    t:4:23: error: expected a name, found `if`
    t:5:17: error: expected an enumerator, found `for`
    t:6:5: error: expected a type parameter, found `int`
    |}]

let%expect_test "an empty file" =
  parse {xx||xx};
  [%expect {| File |}]

let%expect_test "end of file inside constructs" =
  parse {xx|int f(int a, |xx};
  [%expect
    {|
    File
      FnDecl
        Type
          TyBasic 'int'
        'f'
        ParamList
          '('
          Param
            Type
              TyBasic 'int'
            'a'
          ','
    t:1:14: error: expected `)`, found the end of the file
    |}]

let%expect_test "end of file inside a block" =
  parse {xx|int f() { return (1 + |xx};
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
          ReturnStmt
            'return'
            EParen
              '('
              EBinary
                ELit '1'
                '+'
                ErrorTree
    t:1:23: error: expected an expression, found the end of the file
    |}]

let%expect_test "end of file inside a struct" =
  parse {xx|type T = struct { int a; |xx};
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
                  TyBasic 'int'
                MemberDeclarator 'a'
                ';'
    t:1:26: error: expected `}`, found the end of the file
    |}]

(* Recovery: no input may make the parser raise, lose a token or stop. Every
   prefix of each program is parsed, and the program with each one of its
   tokens left out. *)

let programs =
  [
    {xx|type Node = struct { int value; Node*? next; };
type Shape = enum union { double circle; struct { double w, h; } rect; };
type Color = enum : unsigned char { red, green = 2, blue, };
[[nodiscard]] static int(char* fmt, ...)* printer = nullptr;
struct libc::stat st;
typeof(head) other;
alignas(16) char[64] buffer;
static_assert(1 + 1 == 2, "arithmetic");
T id<T, U>(T x, Vec<Vec<U>> ys) { return x; }
int main(int argc, char*[] argv) {
    static int calls = 0;
    auto n = add(argc, 1) >> 2 >= 3 ? xs[1].a!.b : -1;
    Pair<int, char*> p = { .first = n, [0].y = { 1, 2 } };
    T * x; foo(a, b) * c; a < b > d; T (x); xs[i] = 3; a * g(c);
    { int inner = xs[0]; inner >>= 1; }
    [[maybe_unused]] type Local = int[4][*];
    if (x) { return; } while (1) x++;
    return alloc::<int, auto>(p.first);
}
char buf[16]; int (*f)(int); struct point { int x; }; _Atomic(int) a;
module m = n; int s = sizeof(int) + #to_enum(int, x) + _Generic(x, int: 1);|xx};
    {xx|int main() {
    auto a = sizeof(int*) + sizeof x.y + sizeof (x)[0] + sizeof(f(x, g(y))[2]);
    auto b = alignof(T[4]) + alignof(struct { int a; });
    auto c = xs[1..n][..n][1..][..] + (Point){ .x = 1 }.x + (int[]){ 1, 2 }[0];
    auto d = (x) + (y)(z) - (w)[0] + (T[2]){ 1, 2 }[0] + (f(x)){}.y;
    char[] s = "a" "b" u8"c";
    typeof(f(x, y[2])) t = 1..2;
    return f({ 1, 2 }, (m::Vec<int>){});
}
#error "unsupported";
[[a]] #check(int, x);
int g() {
    #warning "todo";
    auto b = #embed "logo" + #to_enum(long, n) + #line - #sizeof_like(f(x), T*, { 1 });
#ifdef X
    return #file[0];
#endif
}
#define N 1
#pragma once
void h() {
    if (a) b(); else if (c) { d(); } else e();
    if (int n = g(); n > 0) return;
    if (T*? p = h()) use(p);
    while (i < n) i++;
    do { i--; } while (i);
    for (int i = 0, j = 1; i < n; i++) continue;
    for (i = 0; ; ) break;
    outer: while (1) { inner: for (;;) { break outer; continue inner; } }
    defer { close(fd); }
    switch (s) {
        case .circle(r): area = r * r;
        case .rect(*r): r.w = 0; [[fallthrough]];
        case 1: case 2: [[a]] default: int x = 1; g(x); break;
    }
    L: switch (int k = kind(); k) { }
    goto out; [[fallthrough]]; else g(); out: x = 1;
    p->x = (int)y + (T)z + (T*)q + (d, e) + max<int>(a, b);
    for (i = 0, j = 0; ; i++, j++) { typedef int local; }
}
typedef unsigned long word;
typedef struct node { int v; } node_t;|xx};
    {xx|module stdio = #include "<stdio.h>";
module both = #include("<a.h>", "b.h");
module m { int x; type T; int f(); module inner { int y = 1; } }
module m2 : S { int x = 1; }
module f(p : S, q : m::T) : R<K = p::Key, V = Vec<Vec<int>>> { int g() { return 0; } }
module g(p : S) : T;
module a = b::c;
module a2 : S = f(x, y::z);
module type S { type Key; int compare(Key a, Key b); module inner { int y; } }
module type A = B;
module type A2 = m::B<N = int*>;
module type A3 = { type T; };
module os : OS = switch (target::os) {
    case target::OS_LINUX: #include "os_linux";
    case target::OS_WINDOWS: win::impl;
    default: f(a);
};
module h(p : { type T; }) { module type Q = S; }
module bad = f(g(x)); module bad2 = f(a)::T; module n = struct end
module F (X : S) = struct end
module type T = sig end; module p = a.b; module q : S with type t = int = r;
int after() { module nested { } return 0; }|xx};
  ]

let survives src =
  let { Lexer.tokens; _ } = Lexer.run src in
  match Parser.parse_file tokens with
  | exception Parser.Stuck _ -> false
  | tree, _ -> Cst.Tokens.lossless tokens tree

let without src (t : Token.t) =
  Format.asprintf "%s%s"
    (String.take (Source.Offset.to_int t.span.start) src)
    (String.drop (Source.Offset.to_int t.span.stop) src)

let%expect_test "no prefix of a program and no missing token stops the parser" =
  List.iter
    (fun src ->
      let prefixes =
        List.init (String.length src + 1) (fun n -> String.take n src)
      in
      let holes = List.map (without src) (Lexer.run src).tokens in
      let inputs = prefixes @ holes in
      let failed = List.filter (fun s -> not (survives s)) inputs in
      (* Counted once, to be printed. *)
      Format.printf "%d inputs, %d failed@."
        ((List.length [@alert "-slow_search"]) inputs)
        ((List.length [@alert "-slow_search"]) failed);
      List.iter (Format.printf "FAILED: %s@.") failed)
    programs;
  [%expect
    {|
    1319 inputs, 0 failed
    2024 inputs, 0 failed
    1214 inputs, 0 failed
    |}]

(* Each is a judgement call that docs/internals/parser.md lists. *)
let%expect_test "judgement calls" =
  parse
    {xx|int f(void);
int() const k;
Vec<auto> v;
void g() {
  a ? b : c = d;
  a + b = c;
  x = (T)-1;
  x = (T)(y);
  x = (T)*p;
  x = (T)&y;
  #m(a < b > (c));
  n = sizeof(a < b > (c));
}|xx};
  [%expect
    {|
    File
      FnDecl
        Type
          TyBasic 'int'
        'f'
        ParamList
          '('
          ErrorTree 'void'
          ')'
        ';'
      VarDecl
        Type
          TyBasic 'int'
          FnSuffix '(' ')'
          'const'
        Variable 'k'
        ';'
      VarDecl
        Type
          TyName
            Path 'Vec'
            TypeArgs
              '<'
              AutoArg 'auto'
              '>'
        Variable 'v'
        ';'
      FnDecl
        Type
          TyBasic 'void'
        'g'
        ParamList '(' ')'
        Block
          '{'
          AssignStmt
            ECond
              EPath
                Path 'a'
              '?'
              EPath
                Path 'b'
              ':'
              EPath
                Path 'c'
            '='
            EPath
              Path 'd'
            ';'
          AssignStmt
            EBinary
              EPath
                Path 'a'
              '+'
              EPath
                Path 'b'
            '='
            EPath
              Path 'c'
            ';'
          AssignStmt
            EPath
              Path 'x'
            '='
            EBinary
              EParen
                '('
                EPath
                  Path 'T'
                ')'
              '-'
              ELit '1'
            ';'
          AssignStmt
            EPath
              Path 'x'
            '='
            ECall
              EParen
                '('
                EPath
                  Path 'T'
                ')'
              ArgList
                '('
                EPath
                  Path 'y'
                ')'
            ';'
          AssignStmt
            EPath
              Path 'x'
            '='
            EBinary
              EParen
                '('
                EPath
                  Path 'T'
                ')'
              '*'
              EPath
                Path 'p'
            ';'
          AssignStmt
            EPath
              Path 'x'
            '='
            EBinary
              EParen
                '('
                EPath
                  Path 'T'
                ')'
              '&'
              EPath
                Path 'y'
            ';'
          ExprStmt
            EMacro
              '#m'
              MacroArgs
                '('
                EBinary
                  EBinary
                    EPath
                      Path 'a'
                    '<'
                    EPath
                      Path 'b'
                  '>'
                  EParen
                    '('
                    EPath
                      Path 'c'
                    ')'
                ')'
            ';'
          AssignStmt
            EPath
              Path 'n'
            '='
            ESizeof
              'sizeof'
              '('
              EBinary
                EBinary
                  EPath
                    Path 'a'
                  '<'
                  EPath
                    Path 'b'
                '>'
                EParen
                  '('
                  EPath
                    Path 'c'
                  ')'
              ')'
            ';'
          '}'
    t:1:7: error: `(void)` is not supported
    |}]
