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

