include Token_intf.Types

let prefix_to_string = function
  | Plain -> ""
  | C_string -> "c"
  | Utf8 -> "u8"
  | Utf16 -> "u"
  | Utf32 -> "U"
  | Wide -> "L"

let pp_string_prefix ppf prefix =
  Format.pp_print_string ppf (prefix_to_string prefix)

(* The text of a token, where [name] says how to give a name: as it is, or in
   backticks if it is a keyword. *)
let text ~name = function
  | Ident (Name s) -> name s
  | Ident (Malformed written) -> written
  | Int_const s | Float_const s -> s
  | Char_const { prefix; text } ->
      Format.asprintf "%a'%s'" pp_string_prefix prefix text
  | String { prefix; text } ->
      Format.asprintf "%a\"%s\"" pp_string_prefix prefix text
  | Macro_name (Name written | Malformed written) ->
      Format.asprintf "#%s" written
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
  | Loop -> "loop"
  | Module -> "module"
  | Type -> "type"
  | Using -> "using"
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
  | QuestionQuestion -> "??"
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
let pp_kind ppf kind = Format.pp_print_string ppf (to_string kind)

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
    Loop;
    Module;
    Type;
    Using;
  ]

(* C23 6.4.1: each of these is another spelling of a keyword. *)
let alternative_spellings =
  [
    ("_Alignas", Alignas);
    ("_Alignof", Alignof);
    ("_Bool", Bool);
    ("_Defer", Defer);
    ("_Static_assert", Static_assert);
    ("_Thread_local", Thread_local);
  ]

module Spellings = Hashtbl.Make (String)

let keyword_table =
  [ List.map (fun k -> (to_string k, k)) keywords; alternative_spellings ]
  |> List.concat |> List.to_seq |> Spellings.of_seq

let keyword s = Spellings.find_opt keyword_table s

let classify = function
  | Ident _ -> Name_token
  | Int_const _ | Float_const _ | Char_const _ | String _ -> Constant_token
  | Macro_name _ -> Macro_token
  | Static | Extern | Constexpr | Auto | Thread_local | Register | Inline
  | Noreturn ->
      Keyword_token Storage_specifier
  | Const | Volatile | Restrict -> Keyword_token Type_qualifier
  | Alignas | Alignof | Bool | Break | Case | Char | Continue | Default | Do
  | Double | Else | Enum | False | Float | For | Goto | If | Int | Long
  | Nullptr | Return | Short | Signed | Sizeof | Static_assert | Struct | Switch
  | True | Typedef | Typeof | Typeof_unqual | Union | Unsigned | Void | While
  | Atomic | Bitint | Complex | Decimal128 | Decimal32 | Decimal64 | Generic
  | Imaginary | Defer | Loop | Module | Type | Using ->
      Keyword_token Other_keyword
  | LBracket | RBracket | LParen | RParen | LBrace | RBrace | Dot | DotDot
  | Ellipsis | Arrow | PlusPlus | MinusMinus | Amp | Star | Plus | Minus | Tilde
  | Bang | Slash | Percent | Shl | Lt | Gt | Le | EqEq | Ne | Caret | Bar
  | AmpAmp | BarBar | Question | QuestionQuestion | Colon | ColonColon | Semi
  | Eq | StarEq | SlashEq | PercentEq | PlusEq | MinusEq | ShlEq | AmpEq
  | CaretEq | BarEq | Comma ->
      Punctuator_token
  | Eof -> End_token

let is_keyword k =
  match classify k with
  | Keyword_token (Storage_specifier | Type_qualifier | Other_keyword) -> true
  | Name_token | Constant_token | Macro_token | Punctuator_token | End_token ->
      false

let is_keyword_name = function
  | Ident (Name s) -> Option.is_some (keyword s)
  | k -> (
      match classify k with
      | Name_token | Constant_token | Macro_token | Keyword_token _
      | Punctuator_token | End_token ->
          false)

let spell_name s =
  if Option.is_some (keyword s) then Format.asprintf "`%s`" s else s

let spelling = text ~name:spell_name
let pp_spelling ppf kind = Format.pp_print_string ppf (spelling kind)
let name t = match t.kind with Ident (Name name) -> Some name | _ -> None
