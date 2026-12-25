open Show

let%expect_test "a module with a body" =
  parse {xx|module m { int x; type T; int f(); }|xx};
  [%expect
    {|
    File
      ModuleDecl
        'module'
        'm'
        ModuleBody
          '{'
          VarDecl
            Type
              TyBasic 'int'
            Variable 'x'
            ';'
          TypeDef 'type' 'T' ';'
          FnDecl
            Type
              TyBasic 'int'
            'f'
            ParamList '(' ')'
            ';'
          '}'
    |}]

let%expect_test "a module ascribed a module type" =
  parse {xx|module m : S { int x = 1; }|xx};
  [%expect
    {|
    File
      ModuleDecl
        'module'
        'm'
        ModuleAscription
          ':'
          MtPath
            Path 'S'
        ModuleBody
          '{'
          VarDecl
            Type
              TyBasic 'int'
            Variable
              'x'
              '='
              ELit '1'
            ';'
          '}'
    |}]

let%expect_test "a functor" =
  parse
    {xx|module f(p : S, q : m::T) : R<K = p::Key> { int g() { return 0; } }|xx};
  [%expect
    {|
    File
      ModuleDecl
        'module'
        'f'
        FunctorParams
          '('
          FunctorParam
            'p'
            ':'
            MtPath
              Path 'S'
          ','
          FunctorParam
            'q'
            ':'
            MtPath
              Path 'm' '::' 'T'
          ')'
        ModuleAscription
          ':'
          MtWith
            Path 'R'
            TypeBindings
              '<'
              TypeBinding
                'K'
                '='
                Type
                  TyName
                    Path 'p' '::' 'Key'
              '>'
        ModuleBody
          '{'
          FnDecl
            Type
              TyBasic 'int'
            'g'
            ParamList '(' ')'
            Block
              '{'
              ReturnStmt
                'return'
                ELit '0'
                ';'
              '}'
          '}'
    |}]

let%expect_test "a functor without its body" =
  parse {xx|module f(p : S) : T;|xx};
  [%expect
    {|
    File
      ModuleDecl
        'module'
        'f'
        FunctorParams
          '('
          FunctorParam
            'p'
            ':'
            MtPath
              Path 'S'
          ')'
        ModuleAscription
          ':'
          MtPath
            Path 'T'
        ';'
    |}]

let%expect_test "module bindings" =
  parse {xx|module a = b::c;
module d : S = e;|xx};
  [%expect
    {|
    File
      ModuleDecl
        'module'
        'a'
        '='
        MePath
          Path 'b' '::' 'c'
        ';'
      ModuleDecl
        'module'
        'd'
        ModuleAscription
          ':'
          MtPath
            Path 'S'
        '='
        MePath
          Path 'e'
        ';'
    |}]

let%expect_test "macro invocations as module expressions" =
  parse
    {xx|module tcp = #include "tcp";
module c = #include("<a.h>", "b.h");
module other = #anything;|xx};
  [%expect
    {|
    File
      ModuleDecl
        'module'
        'tcp'
        '='
        EMacro
          '#include'
          ELit '"tcp"'
        ';'
      ModuleDecl
        'module'
        'c'
        '='
        EMacro
          '#include'
          MacroArgs
            '('
            ELit '"<a.h>"'
            ','
            ELit '"b.h"'
            ')'
        ';'
      ModuleDecl
        'module'
        'other'
        '='
        EMacro '#anything'
        ';'
    |}]

let%expect_test "a functor application" =
  parse {xx|module counts = coll::sorted_map(word_ord, m::n);|xx};
  [%expect
    {|
    File
      ModuleDecl
        'module'
        'counts'
        '='
        MeApply
          Path 'coll' '::' 'sorted_map'
          ModuleArgs
            '('
            Path 'word_ord'
            ','
            Path 'm' '::' 'n'
            ')'
        ';'
    |}]

let%expect_test "a module switch" =
  parse
    {xx|module os : OS = switch (target::os) {
    case target::OS_LINUX: #include "os_linux";
    case 1 + 2: f(a);
    default: generic::os;
};|xx};
  [%expect
    {|
    File
      ModuleDecl
        'module'
        'os'
        ModuleAscription
          ':'
          MtPath
            Path 'OS'
        '='
        MeSwitch
          'switch'
          '('
          EPath
            Path 'target' '::' 'os'
          ')'
          '{'
          ModuleCase
            'case'
            EPath
              Path 'target' '::' 'OS_LINUX'
            ':'
            EMacro
              '#include'
              ELit '"os_linux"'
            ';'
          ModuleCase
            'case'
            EBinary
              ELit '1'
              '+'
              ELit '2'
            ':'
            MeApply
              Path 'f'
              ModuleArgs
                '('
                Path 'a'
                ')'
            ';'
          ModuleCase
            'default'
            ':'
            MePath
              Path 'generic' '::' 'os'
            ';'
          '}'
        ';'
    |}]

let%expect_test "a nested module switch" =
  parse {xx|module m = switch (a) { default: switch (b) { case 1: x; }; };|xx};
  [%expect
    {|
    File
      ModuleDecl
        'module'
        'm'
        '='
        MeSwitch
          'switch'
          '('
          EPath
            Path 'a'
          ')'
          '{'
          ModuleCase
            'default'
            ':'
            MeSwitch
              'switch'
              '('
              EPath
                Path 'b'
              ')'
              '{'
              ModuleCase
                'case'
                ELit '1'
                ':'
                MePath
                  Path 'x'
                ';'
              '}'
            ';'
          '}'
        ';'
    |}]

let%expect_test "module types" =
  parse
    {xx|module type S { type Key; int compare(Key a, Key b); }
module type A = m::B;
module type C = { type T; };|xx};
  [%expect
    {|
    File
      ModuleTypeDecl
        'module'
        'type'
        'S'
        MtBody
          '{'
          TypeDef 'type' 'Key' ';'
          FnDecl
            Type
              TyBasic 'int'
            'compare'
            ParamList
              '('
              Param
                Type
                  TyName
                    Path 'Key'
                'a'
              ','
              Param
                Type
                  TyName
                    Path 'Key'
                'b'
              ')'
            ';'
          '}'
      ModuleTypeDecl
        'module'
        'type'
        'A'
        '='
        MtPath
          Path 'm' '::' 'B'
        ';'
      ModuleTypeDecl
        'module'
        'type'
        'C'
        '='
        MtBody
          '{'
          TypeDef 'type' 'T' ';'
          '}'
        ';'
    |}]

let%expect_test "type bindings" =
  parse
    {xx|module type A = S<N = int*>;
module m : n::S<K = Vec<Vec<int>>, V = char[]> = o;|xx};
  [%expect
    {|
    File
      ModuleTypeDecl
        'module'
        'type'
        'A'
        '='
        MtWith
          Path 'S'
          TypeBindings
            '<'
            TypeBinding
              'N'
              '='
              Type
                TyBasic 'int'
                PointerSuffix '*'
            '>'
        ';'
      ModuleDecl
        'module'
        'm'
        ModuleAscription
          ':'
          MtWith
            Path 'n' '::' 'S'
            TypeBindings
              '<'
              TypeBinding
                'K'
                '='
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
              ','
              TypeBinding
                'V'
                '='
                Type
                  TyBasic 'char'
                  ArraySuffix '[' ']'
              '>'
        '='
        MePath
          Path 'o'
        ';'
    |}]

let%expect_test "a module type written in place" =
  parse
    {xx|module m : { type T; } { type T = int; }
module f(p : { int x; }) { }|xx};
  [%expect
    {|
    File
      ModuleDecl
        'module'
        'm'
        ModuleAscription
          ':'
          MtBody
            '{'
            TypeDef 'type' 'T' ';'
            '}'
        ModuleBody
          '{'
          TypeDef
            'type'
            'T'
            '='
            Type
              TyBasic 'int'
            ';'
          '}'
      ModuleDecl
        'module'
        'f'
        FunctorParams
          '('
          FunctorParam
            'p'
            ':'
            MtBody
              '{'
              VarDecl
                Type
                  TyBasic 'int'
                Variable 'x'
                ';'
              '}'
          ')'
        ModuleBody '{' '}'
    |}]

let%expect_test "nested modules and module types" =
  parse
    {xx|module outer {
    module type S { module f(p : S) : T; type K; }
    module inner = other;
    [[deprecated]] module old { }
}|xx};
  [%expect
    {|
    File
      ModuleDecl
        'module'
        'outer'
        ModuleBody
          '{'
          ModuleTypeDecl
            'module'
            'type'
            'S'
            MtBody
              '{'
              ModuleDecl
                'module'
                'f'
                FunctorParams
                  '('
                  FunctorParam
                    'p'
                    ':'
                    MtPath
                      Path 'S'
                  ')'
                ModuleAscription
                  ':'
                  MtPath
                    Path 'T'
                ';'
              TypeDef 'type' 'K' ';'
              '}'
          ModuleDecl
            'module'
            'inner'
            '='
            MePath
              Path 'other'
            ';'
          ModuleDecl
            AttrSpec
              '['
              '['
              Attr 'deprecated'
              ']'
              ']'
            'module'
            'old'
            ModuleBody '{' '}'
          '}'
    |}]

let%expect_test "module declarations that are broken" =
  parse
    {xx|module = a;
module m b;
module n = c
module o;
module p<T> { }
module q = { int x; };
int after;|xx};
  [%expect
    {|
    File
      ModuleDecl
        'module'
        '='
        MePath
          Path 'a'
        ';'
      ModuleDecl
        'module'
        'm'
        MePath
          Path 'b'
        ';'
      ModuleDecl
        'module'
        'n'
        '='
        MePath
          Path 'c'
      ModuleDecl 'module' 'o' ';'
      ModuleDecl
        'module'
        'p'
        ErrorTree '<' 'T' '>'
        ModuleBody '{' '}'
      ModuleDecl
        'module'
        'q'
        '='
        ErrorTree
          '{'
          VarDecl
            Type
              TyBasic 'int'
            Variable 'x'
            ';'
          '}'
        ';'
      VarDecl
        Type
          TyBasic 'int'
        Variable 'after'
        ';'
    t:1:8: error: expected a module name, found `=`
    t:2:10: error: expected `=`, found `b`
    t:3:13: error: expected `;`, found `module`
    t:4:9: error: a module must have a body, `{ ... }`, or be bound with `=`
    t:5:9: error: a module must not have type parameters
    t:6:12: error: a module with a body must be written without `=`: `module m { ... }`
    |}]

let%expect_test "functors that are broken" =
  parse
    {xx|module f(p) { }
module g(S p) { }
module h() { }
module i(p : S);
module j(p : S) = k;
int after;|xx};
  [%expect
    {|
    File
      ModuleDecl
        'module'
        'f'
        FunctorParams
          '('
          FunctorParam 'p'
          ')'
        ModuleBody '{' '}'
      ModuleDecl
        'module'
        'g'
        FunctorParams
          '('
          FunctorParam
            'S'
            ErrorTree 'p'
          ')'
        ModuleBody '{' '}'
      ModuleDecl
        'module'
        'h'
        FunctorParams '(' ')'
        ModuleBody '{' '}'
      ModuleDecl
        'module'
        'i'
        FunctorParams
          '('
          FunctorParam
            'p'
            ':'
            MtPath
              Path 'S'
          ')'
        ';'
      ModuleDecl
        'module'
        'j'
        FunctorParams
          '('
          FunctorParam
            'p'
            ':'
            MtPath
              Path 'S'
          ')'
        '='
        MePath
          Path 'k'
        ';'
      VarDecl
        Type
          TyBasic 'int'
        Variable 'after'
        ';'
    t:1:10: error: a functor parameter must be a name, `:` and a module type
    t:2:10: error: a functor parameter must be a name, `:` and a module type
    t:3:10: error: expected a functor parameter, found `)`
    t:4:16: error: a functor declared without its body must have a module type: `module f(p : S) : T;`
    t:5:17: error: a functor must have a body: `module f(p : S) { ... }`
    |}]

let%expect_test "functor applications that are rejected" =
  parse
    {xx|module a = f(1);
module b = f(g(x));
module c = f(x)::y;
module d = f(x + y, z);
f(a)::T v;
int after;|xx};
  [%expect
    {|
    File
      ModuleDecl
        'module'
        'a'
        '='
        MeApply
          Path 'f'
          ModuleArgs
            '('
            ErrorTree '1'
            ')'
        ';'
      ModuleDecl
        'module'
        'b'
        '='
        MeApply
          Path 'f'
          ModuleArgs
            '('
            ErrorTree
              Path 'g'
              '('
              'x'
              ')'
            ')'
        ';'
      ModuleDecl
        'module'
        'c'
        '='
        MeApply
          Path 'f'
          ModuleArgs
            '('
            Path 'x'
            ')'
        ErrorTree '::' 'y'
        ';'
      ModuleDecl
        'module'
        'd'
        '='
        MeApply
          Path 'f'
          ModuleArgs
            '('
            ErrorTree
              Path 'x'
              '+'
              'y'
            ','
            Path 'z'
            ')'
        ';'
      VarDecl
        Type
          TyName
            Path 'f'
          FnSuffix
            '('
            Param
              Type
                TyName
                  Path 'a'
            ')'
          ErrorTree '::' 'T'
        Variable 'v'
        ';'
      VarDecl
        Type
          TyBasic 'int'
        Variable 'after'
        ';'
    t:1:14: error: a functor argument must be a module path
    t:2:14: error: whether a functor application may be an argument is not decided yet
    t:3:16: error: whether a functor application may be used in a path is not decided yet
    t:4:14: error: a functor argument must be a module path
    t:5:5: error: whether a functor application may be used in a path is not decided yet
    |}]

let%expect_test "module types that are broken" =
  parse
    {xx|module type { }
module type S T;
module type U;
module type V<T> { }
module m : S<int> { }
module n : S<K> { }
int after;|xx};
  [%expect
    {|
    File
      ModuleTypeDecl
        'module'
        'type'
        MtBody '{' '}'
      ModuleTypeDecl
        'module'
        'type'
        'S'
        MtPath
          Path 'T'
        ';'
      ModuleTypeDecl 'module' 'type' 'U' ';'
      ModuleTypeDecl
        'module'
        'type'
        'V'
        ErrorTree '<' 'T' '>'
        MtBody '{' '}'
      ModuleDecl
        'module'
        'm'
        ModuleAscription
          ':'
          MtWith
            Path 'S'
            TypeBindings
              '<'
              ErrorTree
                Type
                  TyBasic 'int'
              '>'
        ModuleBody '{' '}'
      ModuleDecl
        'module'
        'n'
        ModuleAscription
          ':'
          MtWith
            Path 'S'
            TypeBindings
              '<'
              TypeBinding 'K'
              '>'
        ModuleBody '{' '}'
      VarDecl
        Type
          TyBasic 'int'
        Variable 'after'
        ';'
    t:1:13: error: expected a module type name, found `{`
    t:2:15: error: expected `=`, found `T`
    t:3:14: error: expected `{` or `=`, found `;`
    t:4:14: error: a module type must not have parameters
    t:5:14: error: a type binding must be written `name = type`
    t:6:15: error: a type binding must be written `name = type`
    |}]

let%expect_test "module switches that are broken" =
  parse
    {xx|module a = switch (x) { case 1: { } case 2 b; default: c };
module d = switch (x) { };
module e = switch (x) { f; default: g; };
int after;|xx};
  [%expect
    {|
    File
      ModuleDecl
        'module'
        'a'
        '='
        MeSwitch
          'switch'
          '('
          EPath
            Path 'x'
          ')'
          '{'
          ModuleCase
            'case'
            ELit '1'
            ':'
            ErrorTree '{' '}'
          ModuleCase
            'case'
            ELit '2'
            MePath
              Path 'b'
            ';'
          ModuleCase
            'default'
            ':'
            MePath
              Path 'c'
          '}'
        ';'
      ModuleDecl
        'module'
        'd'
        '='
        MeSwitch
          'switch'
          '('
          EPath
            Path 'x'
          ')'
          '{'
          '}'
        ';'
      ModuleDecl
        'module'
        'e'
        '='
        MeSwitch
          'switch'
          '('
          EPath
            Path 'x'
          ')'
          '{'
          ErrorTree 'f' ';'
          ModuleCase
            'default'
            ':'
            MePath
              Path 'g'
            ';'
          '}'
        ';'
      VarDecl
        Type
          TyBasic 'int'
        Variable 'after'
        ';'
    t:1:33: error: a case of a module switch must be a module expression
    t:1:44: error: expected `:`, found `b`
    t:1:58: error: expected `;`, found `}`
    t:2:25: error: expected `case` or `default`, found `}`
    t:3:25: error: expected `case` or `default`, found `f`
    |}]

let%expect_test "OCaml spellings of modules" =
  parse
    {xx|module a = struct end;
module b = functor (p : S) -> struct end;
module c : S with type T = int { }
module d = e.f;
int after;|xx};
  [%expect
    {|
    File
      ModuleDecl
        'module'
        'a'
        '='
        ErrorTree 'struct' 'end'
        ';'
      ModuleDecl
        'module'
        'b'
        '='
        ErrorTree 'functor' '(' 'p' ':' 'S' ')' '->' 'struct' 'end'
        ';'
      ModuleDecl
        'module'
        'c'
        ModuleAscription
          ':'
          MtPath
            Path 'S'
          ErrorTree
            'with'
            'type'
            TypeBinding
              'T'
              '='
              Type
                TyBasic 'int'
        ModuleBody '{' '}'
      ModuleDecl
        'module'
        'd'
        '='
        MePath
          Path 'e'
          ErrorTree '.' 'f'
        ';'
      VarDecl
        Type
          TyBasic 'int'
        Variable 'after'
        ';'
    t:1:12: error: the body of a module must be written in braces after its name: `module m { ... }`
    t:2:12: error: the parameters of a functor must be written after its name: `module f(p : S) { ... }`
    t:3:14: error: an abstract type of a module type must be defined in angle brackets: `S<N = T>`
    t:4:13: error: the names of a module path must be separated by `::`
    |}]

let%expect_test "a module in a function" =
  parse {xx|void f() { module m = n; }|xx};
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
          ModuleDecl
            'module'
            'm'
            '='
            MePath
              Path 'n'
            ';'
          '}'
    t:1:12: error: a module must not be declared inside a function
    |}]

let%expect_test "using" =
  parse {xx|using m::a; using m::{a, b}; using module m::n;|xx};
  [%expect
    {|
    File
      UsingDecl
        'using'
        Path 'm' '::' 'a'
        ';'
      UsingDecl
        'using'
        Path 'm'
        '::'
        UsingNames '{' 'a' ',' 'b' '}'
        ';'
      UsingDecl
        'using'
        'module'
        Path 'm' '::' 'n'
        ';'
    |}]

let%expect_test "a using that is broken" =
  parse {xx|using a; using m::*; using T = int; using module; int after;|xx};
  [%expect
    {|
    File
      UsingDecl
        'using'
        Path 'a'
        ';'
      UsingDecl
        'using'
        Path 'm'
        ErrorTree '::' '*'
        ';'
      UsingDecl
        'using'
        Path 'T'
        ErrorTree '=' 'int'
        ';'
      UsingDecl 'using' 'module' ';'
      VarDecl
        Type
          TyBasic 'int'
        Variable 'after'
        ';'
    t:1:7: error: a `using` must give the path of a name in a module: `using m::name;`
    t:1:19: error: every name of a module must be brought in with `using module m;`
    t:1:30: error: a type must be named with `type`: `type N = T;`
    t:1:49: error: expected a module name, found `;`
    |}]
