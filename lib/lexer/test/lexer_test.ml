let dump_with ~joined_mark src =
  let { Lexer.tokens; diagnostics; comments } = Lexer.run src in
  let buf = Buffer.create 64 in
  let last_line = ref 0 in
  List.iter
    (fun (t : Token.t) ->
      if t.line <> !last_line then (
        if Buffer.length buf > 0 then Buffer.add_char buf '\n';
        Buffer.add_string buf (Printf.sprintf "%d:%d " t.line t.col);
        last_line := t.line)
      else Buffer.add_char buf ' ';
      Buffer.add_string buf
        (match t.spacing with Joined -> joined_mark | Spaced -> "");
      Buffer.add_string buf (Token.spelling t.kind))
    tokens;
  print_endline (Buffer.contents buf);
  List.iter
    (fun (sp : Source.Span.t) ->
      Printf.printf "comment %s: %s\n" (Source.Span.to_string sp)
        (String.sub src sp.start (sp.stop - sp.start)))
    comments;
  List.iter (fun d -> print_endline (Source.Diagnostic.to_string d)) diagnostics

(* Each line starts with the line and column of its first token. *)
let dump = dump_with ~joined_mark:""

(* The same, with [^] before a token that is joined to the one before it. *)
let dump_joined = dump_with ~joined_mark:"^"

let%expect_test "a function" =
  dump {xx|int main(int argc, char*[] argv) {
    return 0;
}|xx};
  [%expect
    {|
    1:0 int main ( int argc , char * [ ] argv ) {
    2:4 return 0 ;
    3:0 } EOF
    |}]

let%expect_test "C23 keywords" =
  dump
    {xx|alignas alignof auto bool break case char const constexpr continue default do
double else enum extern false float for goto if inline int long nullptr
register restrict return short signed sizeof static static_assert struct
switch thread_local true typedef typeof typeof_unqual union unsigned void
volatile while _Atomic _BitInt _Complex _Decimal128 _Decimal32 _Decimal64
_Generic _Imaginary _Noreturn|xx};
  [%expect
    {|
    1:0 alignas alignof auto bool break case char const constexpr continue default do
    2:0 double else enum extern false float for goto if inline int long nullptr
    3:0 register restrict return short signed sizeof static static_assert struct
    4:0 switch thread_local true typedef typeof typeof_unqual union unsigned void
    5:0 volatile while _Atomic _BitInt _Complex _Decimal128 _Decimal32 _Decimal64
    6:0 _Generic _Imaginary _Noreturn EOF
    |}]

let%expect_test "alternative keyword spellings" =
  dump {xx|_Alignas _Alignof _Bool _Static_assert _Thread_local|xx};
  [%expect {| 1:0 alignas alignof bool static_assert thread_local EOF |}]

let%expect_test "added and reserved keywords" =
  dump {xx|defer fallthrough module type as|xx};
  [%expect {| 1:0 defer fallthrough module type as EOF |}]

let%expect_test "identifiers" =
  dump {xx|x _x x1 Foo foo_bar __func__ typ deferred modules If|xx};
  [%expect {| 1:0 x _x x1 Foo foo_bar __func__ typ deferred modules If EOF |}]

let%expect_test "raw identifiers are never keywords" =
  dump {xx|`type` `x` s.`type` `if`(`int`) `Foo`|xx};
  [%expect {| 1:0 `type` x s . `type` `if` ( `int` ) Foo EOF |}]

let%expect_test "a raw identifier and the plain name are the same token" =
  dump {xx|`x` x|xx};
  [%expect {| 1:0 x x EOF |}]

let%expect_test "raw identifiers that are not names" =
  dump {xx|a `` b `a b` c `1x` d `é` e|xx};
  [%expect
    {|
    1:0 a `` b `a b` c `1x` d `é` e EOF
    error 2..4: empty raw identifier
    error 7..12: a raw identifier must be one name: a letter or `_`, then letters, digits and `_`
    error 15..19: a raw identifier must be one name: a letter or `_`, then letters, digits and `_`
    error 22..26: a raw identifier must be one name: a letter or `_`, then letters, digits and `_`
    |}]

let%expect_test "unterminated raw identifiers" =
  dump "a `type\nb `\nc `x\n#`\n#``";
  [%expect
    {|
    1:0 a `type`
    2:0 b `
    3:0 c x
    4:0 #`
    5:0 #`` EOF
    error 2..7: unterminated raw identifier
    error 10..11: unterminated raw identifier
    error 14..16: unterminated raw identifier
    error 18..19: unterminated raw identifier
    error 21..23: empty raw identifier
    |}]

let%expect_test "integer constants" =
  dump {xx|0 7 42 1'000'000 017 0'17 0x1F 0XaB'cd 0b1010 0B1'0|xx};
  [%expect {| 1:0 0 7 42 1'000'000 017 0'17 0x1F 0XaB'cd 0b1010 0B1'0 EOF |}]

let%expect_test "integer suffixes" =
  dump
    {xx|1u 1U 1l 1L 1ll 1LL 1ul 1lu 1ULL 1llu 1wb 1WB 1uwb 1wbu 0x1Fu 0b1l 07u|xx};
  [%expect
    {| 1:0 1u 1U 1l 1L 1ll 1LL 1ul 1lu 1ULL 1llu 1wb 1WB 1uwb 1wbu 0x1Fu 0b1l 07u EOF |}]

let%expect_test "floating constants" =
  dump
    {xx|1.0 1. .5 1e10 1E+10 2.5e-3 1'0.0'1 09.5 1.f 1.0F 1.0l 1.0L 1.0df 1.0dd 1.0dl 1e5f|xx};
  [%expect
    {| 1:0 1.0 1. .5 1e10 1E+10 2.5e-3 1'0.0'1 09.5 1.f 1.0F 1.0l 1.0L 1.0df 1.0dd 1.0dl 1e5f EOF |}]

let%expect_test "hexadecimal floating constants" =
  dump {xx|0x1p3 0x1.8p0 0x.8p-1 0X1.P+2 0x1p3f 0x1.8p0L|xx};
  [%expect {| 1:0 0x1p3 0x1.8p0 0x.8p-1 0X1.P+2 0x1p3f 0x1.8p0L EOF |}]

let%expect_test "a final . before another . is not part of a constant" =
  dump_joined {xx|1..2 xs[1..] xs[..2] xs[a..b] 1.5..2.5 1. .2 0x1..2 1...|xx};
  [%expect
    {| 1:0 1 ^.. ^2 xs ^[ ^1 ^.. ^] xs ^[ ^.. ^2 ^] xs ^[ ^a ^.. ^b ^] 1.5 ^.. ^2.5 1. .2 0x1 ^.. ^2 1 ^... EOF |}]

let%expect_test "a number is a token of its own, not a pp-number" =
  dump_joined {xx|0xe+1 1e+5 1.2.3 x.0|xx};
  [%expect {| 1:0 0xe ^+ ^1 1e+5 1.2 ^.3 x ^.0 EOF |}]

let%expect_test "invalid numbers" =
  dump
    {xx|12abc 0x 0xg 0b 0b2 0b102 08 019 1_000 1e 1e+ 0x1p 1.5e 10uu 1lul 1.0x 0x1.8 0x1.8q 1.foo|xx};
  [%expect
    {|
    1:0 12abc 0x 0xg 0b 0b2 0b102 08 019 1_000 1e 1e + 0x1p 1.5e 10uu 1lul 1.0x 0x1.8 0x1.8q 1.foo EOF
    error 0..5: invalid number `12abc`
    error 6..8: invalid number `0x`
    error 9..12: invalid number `0xg`
    error 13..15: invalid number `0b`
    error 16..19: invalid number `0b2`
    error 20..25: invalid number `0b102`
    error 26..28: invalid number `08`
    error 29..32: invalid number `019`
    error 33..38: invalid number `1_000`
    error 39..41: invalid number `1e`
    error 42..44: invalid number `1e`
    error 46..50: invalid number `0x1p`
    error 51..55: invalid number `1.5e`
    error 56..60: invalid number `10uu`
    error 61..65: invalid number `1lul`
    error 66..70: invalid number `1.0x`
    error 71..76: invalid number `0x1.8`
    error 77..83: invalid number `0x1.8q`
    error 84..89: invalid number `1.foo`
    |}]

let%expect_test "an invalid slice bound" =
  dump {xx|09..2|xx};
  [%expect {|
    1:0 09 .. 2 EOF
    error 0..2: invalid number `09`
    |}]

let%expect_test "character constants" =
  dump {xx|'a' '\n' '\'' '\\' '\x41' '\0' 'ab' u8'a' u'a' U'a' L'a' 'é'|xx};
  [%expect
    {| 1:0 'a' '\n' '\'' '\\' '\x41' '\0' 'ab' u8'a' u'a' U'a' L'a' 'é' EOF |}]

let%expect_test "empty and unterminated character constants" =
  dump "'' x\n'a\n'\\'\n'";
  [%expect
    {|
    1:0 '' x
    2:0 'a
    3:0 '\'
    4:0 ' EOF
    error 0..2: empty character constant
    error 5..7: unterminated character constant
    error 8..11: unterminated character constant
    error 12..13: unterminated character constant
    |}]

let%expect_test "string literals with each prefix" =
  dump {xx|"a" c"a" u8"a" u"a" U"a" L"a" ""|xx};
  [%expect {| 1:0 "a" c"a" u8"a" u"a" U"a" L"a" "" EOF |}]

let%expect_test "escapes are kept as written" =
  dump {xx|"a\nb" "q\"q" "\\" "\x41\101" c"\0"|xx};
  [%expect {| 1:0 "a\nb" "q\"q" "\\" "\x41\101" c"\0" EOF |}]

let%expect_test "a prefix is joined to its string" =
  dump {xx|c "a" u8 "a" cc"a" x"a" c8"a"|xx};
  [%expect {| 1:0 c "a" u8 "a" cc "a" x "a" c8 "a" EOF |}]

let%expect_test "c with another prefix is not decided" =
  dump {xx|cu8"a" cu"a" cU"a" cL"a" u8c"a" uc"a" Uc"a" Lc"a"|xx};
  [%expect
    {|
    1:0 c"a" c"a" c"a" c"a" c"a" c"a" c"a" c"a" EOF
    error 0..3: the string prefix `cu8` is not supported: whether `c` combines with another prefix is not decided yet
    error 7..9: the string prefix `cu` is not supported: whether `c` combines with another prefix is not decided yet
    error 13..15: the string prefix `cU` is not supported: whether `c` combines with another prefix is not decided yet
    error 19..21: the string prefix `cL` is not supported: whether `c` combines with another prefix is not decided yet
    error 25..28: the string prefix `u8c` is not supported: whether `c` combines with another prefix is not decided yet
    error 32..34: the string prefix `uc` is not supported: whether `c` combines with another prefix is not decided yet
    error 38..40: the string prefix `Uc` is not supported: whether `c` combines with another prefix is not decided yet
    error 44..46: the string prefix `Lc` is not supported: whether `c` combines with another prefix is not decided yet
    |}]

let%expect_test "unterminated strings" =
  dump "s = \"oops;\nt = c\"x\\\"\nu = \"";
  [%expect
    {|
    1:0 s = "oops;"
    2:0 t = c"x\""
    3:0 u = "" EOF
    error 4..10: unterminated string literal
    error 15..20: unterminated string literal
    error 25..26: unterminated string literal
    |}]

let%expect_test "adjacent string literals are separate tokens" =
  dump {xx|"a" "b" c"c"|xx};
  [%expect {| 1:0 "a" "b" c"c" EOF |}]

let%expect_test "macro names" =
  dump_joined
    {xx|#as(int, x) #include "x" #if #else #sizeof #type #_x1 #`type` %:as|xx};
  [%expect
    {| 1:0 #as ^( ^int ^, x ^) #include "x" #if #else #sizeof #type #_x1 #type #as EOF |}]

let%expect_test "a lone #" =
  dump {xx|# include # 1 #"x" ## #|xx};
  [%expect
    {|
    1:2 include 1 "x" EOF
    error 0..1: `#` must be directly followed by a macro name, as in `#include`
    error 10..11: `#` must be directly followed by a macro name, as in `#include`
    error 14..15: `#` must be directly followed by a macro name, as in `#include`
    error 19..20: `#` must be directly followed by a macro name, as in `#include`
    error 20..21: `#` must be directly followed by a macro name, as in `#include`
    error 22..23: `#` must be directly followed by a macro name, as in `#include`
    |}]

let%expect_test "C23 punctuators" =
  dump
    {xx|[ ] ( ) { } . -> ++ -- & * + - ~ ! / % << < > <= == != ^ | && || ? : :: ; ... = *= /= %= += -= <<= &= ^= |= ,|xx};
  [%expect
    {| 1:0 [ ] ( ) { } . -> ++ -- & * + - ~ ! / % << < > <= == != ^ | && || ? : :: ; ... = *= /= %= += -= <<= &= ^= |= , EOF |}]

let%expect_test "added punctuators" =
  dump {xx|.. ?. a?.b a..b|xx};
  [%expect {| 1:0 .. ?. a ?. b a .. b EOF |}]

let%expect_test "?. is not a token before a digit" =
  dump_joined {xx|a?.5:b a?.b a?.x5 a ?. 5 a?..5|xx};
  [%expect {| 1:0 a ^? ^.5 ^: ^b a ^?. ^b a ^?. ^x5 a ?. 5 a ^?. ^.5 EOF |}]

let%expect_test "digraphs" =
  dump {xx|<: :> <% %> %:as|xx};
  [%expect {| 1:0 [ ] { } #as EOF |}]

let%expect_test "> is always one token" =
  dump_joined
    {xx|Vec<Vec<int>> v;
a >> b
a >>= b
a > > b
a >= b
a > = b
a >>> b
a >
> b
a >/**/> b|xx};
  [%expect
    {|
    1:0 Vec ^< ^Vec ^< ^int ^> ^> v ^;
    2:0 a > ^> b
    3:0 a > ^> ^= b
    4:0 a > > b
    5:0 a > ^= b
    6:0 a > = b
    7:0 a > ^> ^> b
    8:0 a >
    9:0 > b
    10:0 a > > b EOF
    comment 74..78: /**/
    |}]

let%expect_test "longest match" =
  dump_joined
    {xx|a+++b a---b a<<=b a<<<b a->b a::b a:::b a....b a&&&b a|||b a==b a===b a!=b a<=b|xx};
  [%expect
    {| 1:0 a ^++ ^+ ^b a ^-- ^- ^b a ^<<= ^b a ^<< ^< ^b a ^-> ^b a ^:: ^b a ^:: ^: ^b a ^... ^. ^b a ^&& ^& ^b a ^|| ^| ^b a ^== ^b a ^== ^= ^b a ^!= ^b a ^<= ^b EOF |}]

let%expect_test "comments" =
  dump
    "a // line\n\
     /* block */ b /* two\n\
     lines */ c\n\
     /* not /* nested */ d */\n\
     /**/ e // last";
  [%expect
    {|
    1:0 a
    2:12 b
    3:9 c
    4:20 d * /
    5:5 e EOF
    comment 2..9: // line
    comment 10..21: /* block */
    comment 24..39: /* two
    lines */
    comment 42..61: /* not /* nested */
    comment 67..71: /**/
    comment 74..81: // last
    |}]

let%expect_test "a comment is not a string and a string is not a comment" =
  dump {xx|"// no" "/* no */" /* "no" */ '/' // "no|xx};
  [%expect
    {|
    1:0 "// no" "/* no */" '/' EOF
    comment 19..29: /* "no" */
    comment 34..40: // "no
    |}]

let%expect_test "unterminated block comment" =
  dump "a /* open\nb";
  [%expect
    {|
    1:0 a
    2:1 EOF
    comment 2..11: /* open
    b
    error 2..4: unterminated block comment
    |}]

let%expect_test "line splices" =
  dump_joined
    "in\\\n\
     t x\\\n\
    \ = 1\\\n\
     0;\n\
     \"a\\\n\
     b\" >\\\n\
     > // comment \\\n\
     still comment\n\
     y \\\r\n\
     z";
  [%expect
    {|
    1:0 int
    2:2 x
    3:1 = 10
    4:1 ^;
    5:0 "ab"
    6:3 >
    7:0 ^>
    9:0 y
    10:0 z EOF
    comment 30..56: // comment \
    still comment
    |}]

let%expect_test "a diagnostic after a splice points into the source" =
  dump "a \\\n $ \\\n b";
  [%expect
    {|
    1:0 a
    3:1 b EOF
    error 5..6: unexpected character `$`
    |}]

let%expect_test "a backslash that is not a splice" =
  dump "a \\ b \\";
  [%expect
    {|
    1:0 a b EOF
    error 2..3: unexpected character `\`
    error 6..7: unexpected character `\`
    |}]

let%expect_test "white space" =
  dump "a\tb\r\nc\011d\012e";
  [%expect {|
    1:0 a b
    2:0 c d e EOF
    |}]

let%expect_test "unexpected characters" =
  dump "a $ b @ c λ d \001 e \255";
  [%expect
    {|
    1:0 a b c d e EOF
    error 2..3: unexpected character `$`
    error 6..7: unexpected character `@`
    error 10..12: unexpected character `λ`
    error 15..16: unexpected character `\x01`
    error 19..20: unexpected character `\xFF`
    |}]

let%expect_test "empty input" =
  dump "";
  [%expect {| 1:0 EOF |}]
