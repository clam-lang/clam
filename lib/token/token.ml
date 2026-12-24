include Token_intf.Types

let prefix_to_string = function
  | Plain -> ""
  | C_string -> "c"
  | Utf8 -> "u8"
  | Utf16 -> "u"
  | Utf32 -> "U"
  | Wide -> "L"

let text ~name = function
  | Ident (Name s) -> name s
  | Ident (Malformed written) -> written
  | Int_const s | Float_const s | Char_const s -> s
  | String { prefix; text } -> prefix_to_string prefix ^ "\"" ^ text ^ "\""
  | Macro_name (Name s) -> "#" ^ s
  | Macro_name (Malformed written) -> "#" ^ written
  | Alignas -> "alignas"
  | Alignof -> "alignof"
  | Auto -> "auto"
  | Bool -> "bool"
  | Break -> "break"
  | Case -> "case"
  | Char -> "char"
  | Const -> "const"
  | Constexpr -> "constexpr"
  | Continue -> "continue"
  | Default -> "default"
  | Do -> "do"
  | Double -> "double"
  | Else -> "else"
  | Enum -> "enum"
  | Extern -> "extern"
  | False -> "false"
  | Float -> "float"
  | For -> "for"
  | Goto -> "goto"
  | If -> "if"
  | Inline -> "inline"
  | Int -> "int"
  | Long -> "long"
  | Nullptr -> "nullptr"
  | Register -> "register"
  | Restrict -> "restrict"
  | Return -> "return"
  | Short -> "short"
  | Signed -> "signed"
  | Sizeof -> "sizeof"
  | Static -> "static"
  | Static_assert -> "static_assert"
  | Struct -> "struct"
  | Switch -> "switch"
  | Thread_local -> "thread_local"
  | True -> "true"
  | Typedef -> "typedef"
  | Typeof -> "typeof"
  | Typeof_unqual -> "typeof_unqual"
  | Union -> "union"
  | Unsigned -> "unsigned"
  | Void -> "void"
  | Volatile -> "volatile"
  | While -> "while"
  | Atomic -> "_Atomic"
  | Bitint -> "_BitInt"
  | Complex -> "_Complex"
  | Decimal128 -> "_Decimal128"
  | Decimal32 -> "_Decimal32"
  | Decimal64 -> "_Decimal64"
  | Generic -> "_Generic"
  | Imaginary -> "_Imaginary"
  | Noreturn -> "_Noreturn"
  | Defer -> "defer"
  | Fallthrough -> "fallthrough"
  | Module -> "module"
  | Type -> "type"
  | As -> "as"
  | LBracket -> "["
  | RBracket -> "]"
  | LParen -> "("
  | RParen -> ")"
  | LBrace -> "{"
  | RBrace -> "}"
  | Dot -> "."
  | DotDot -> ".."
  | Ellipsis -> "..."
  | Arrow -> "->"
  | PlusPlus -> "++"
  | MinusMinus -> "--"
  | Amp -> "&"
  | Star -> "*"
  | Plus -> "+"
  | Minus -> "-"
  | Tilde -> "~"
  | Bang -> "!"
  | Slash -> "/"
  | Percent -> "%"
  | Shl -> "<<"
  | Lt -> "<"
  | Gt -> ">"
  | Le -> "<="
  | EqEq -> "=="
  | Ne -> "!="
  | Caret -> "^"
  | Bar -> "|"
  | AmpAmp -> "&&"
  | BarBar -> "||"
  | Question -> "?"
  | QuestionDot -> "?."
  | Colon -> ":"
  | ColonColon -> "::"
  | Semi -> ";"
  | Eq -> "="
  | StarEq -> "*="
  | SlashEq -> "/="
  | PercentEq -> "%="
  | PlusEq -> "+="
  | MinusEq -> "-="
  | ShlEq -> "<<="
  | AmpEq -> "&="
  | CaretEq -> "^="
  | BarEq -> "|="
  | Comma -> ","
  | Eof -> "EOF"

let to_string = text ~name:Fun.id

let keywords =
  [
    Alignas;
    Alignof;
    Auto;
    Bool;
    Break;
    Case;
    Char;
    Const;
    Constexpr;
    Continue;
    Default;
    Do;
    Double;
    Else;
    Enum;
    Extern;
    False;
    Float;
    For;
    Goto;
    If;
    Inline;
    Int;
    Long;
    Nullptr;
    Register;
    Restrict;
    Return;
    Short;
    Signed;
    Sizeof;
    Static;
    Static_assert;
    Struct;
    Switch;
    Thread_local;
    True;
    Typedef;
    Typeof;
    Typeof_unqual;
    Union;
    Unsigned;
    Void;
    Volatile;
    While;
    Atomic;
    Bitint;
    Complex;
    Decimal128;
    Decimal32;
    Decimal64;
    Generic;
    Imaginary;
    Noreturn;
    Defer;
    Fallthrough;
    Module;
    Type;
    As;
  ]

(* C23 6.4.1: each of these is another spelling of a keyword. *)
let alternative_spellings =
  [
    ("_Alignas", Alignas);
    ("_Alignof", Alignof);
    ("_Bool", Bool);
    ("_Static_assert", Static_assert);
    ("_Thread_local", Thread_local);
  ]

let keyword_table =
  Hashtbl.of_seq
    (List.to_seq
       (List.map (fun k -> (to_string k, k)) keywords @ alternative_spellings))

let keyword s = Hashtbl.find_opt keyword_table s

let is_keyword_name = function
  | Ident (Name s) -> Option.is_some (keyword s)
  | Ident (Malformed _)
  | Int_const _ | Float_const _ | Char_const _ | String _ | Macro_name _
  | Alignas | Alignof | Auto | Bool | Break | Case | Char | Const | Constexpr
  | Continue | Default | Do | Double | Else | Enum | Extern | False | Float
  | For | Goto | If | Inline | Int | Long | Nullptr | Register | Restrict
  | Return | Short | Signed | Sizeof | Static | Static_assert | Struct | Switch
  | Thread_local | True | Typedef | Typeof | Typeof_unqual | Union | Unsigned
  | Void | Volatile | While | Atomic | Bitint | Complex | Decimal128 | Decimal32
  | Decimal64 | Generic | Imaginary | Noreturn | Defer | Fallthrough | Module
  | Type | As | LBracket | RBracket | LParen | RParen | LBrace | RBrace | Dot
  | DotDot | Ellipsis | Arrow | PlusPlus | MinusMinus | Amp | Star | Plus
  | Minus | Tilde | Bang | Slash | Percent | Shl | Lt | Gt | Le | EqEq | Ne
  | Caret | Bar | AmpAmp | BarBar | Question | QuestionDot | Colon | ColonColon
  | Semi | Eq | StarEq | SlashEq | PercentEq | PlusEq | MinusEq | ShlEq | AmpEq
  | CaretEq | BarEq | Comma | Eof ->
      false

let spell_name s = if Option.is_some (keyword s) then "`" ^ s ^ "`" else s
let spelling = text ~name:spell_name

let eof ~line ~col offset =
  {
    kind = Eof;
    span = Source.Span.make offset offset;
    line;
    col;
    spacing = Spaced;
  }
