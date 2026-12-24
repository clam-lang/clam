{
open Source

type state = {
  src : string;
  mutable diagnostics : Diagnostic.t list;  (** newest first *)
  mutable comments : Span.t list;  (** newest first *)
}

type scanned = Tok of Token.kind | Skip | End

let report st d = st.diagnostics <- d :: st.diagnostics
let comment st start stop = st.comments <- Span.make start stop :: st.comments

let lexeme_span lexbuf =
  Span.make (Lexing.lexeme_start lexbuf) (Lexing.lexeme_end lexbuf)

let from start lexbuf = Span.make start (Lexing.lexeme_end lexbuf)
let text st (span : Span.t) = String.sub st.src span.start (span.stop - span.start)

(* Give back the last [n] characters of the lexeme. *)
let retreat lexbuf n =
  let p = lexbuf.Lexing.lex_curr_p in
  lexbuf.Lexing.lex_curr_pos <- lexbuf.Lexing.lex_curr_pos - n;
  lexbuf.Lexing.lex_curr_p <- { p with pos_cnum = p.pos_cnum - n }

let next_char st lexbuf =
  let i = Lexing.lexeme_end lexbuf in
  if i < String.length st.src then Some st.src.[i] else None

let is_digit c = c >= '0' && c <= '9'

let unterminated_block_comment st span =
  report st
    (Diagnostic.error ~label:"must be closed with `*/`" span
       "unterminated block comment")

let unterminated_string st span =
  report st
    (Diagnostic.error ~label:"missing closing `\"`"
       ~notes:[ "a string literal must end on the line it starts on" ]
       span "unterminated string literal")

let unterminated_char st span =
  report st
    (Diagnostic.error ~label:"missing closing `'`"
       ~notes:[ "a character constant must end on the line it starts on" ]
       span "unterminated character constant")

let empty_char st span =
  report st
    (Diagnostic.error ~label:"must hold a character" span
       "empty character constant")

let undecided_prefix st span prefix =
  let other = String.concat "" (String.split_on_char 'c' prefix) in
  report st
    (Diagnostic.error
       ~label:(Printf.sprintf "write `c\"...\"` or `%s\"...\"`" other)
       span
       (Printf.sprintf
          "the string prefix `%s` is not supported: whether `c` combines with \
           another prefix is not decided yet"
          prefix))

let lone_hash st span =
  report st
    (Diagnostic.error ~label:"no name follows this `#`" span
       "`#` must be directly followed by a macro name, as in `#include`")

let spaced_hash st span name =
  report st
    (Diagnostic.error ~label:"white space after this `#`" span
       (Printf.sprintf
          "`#` must be directly followed by the macro name: `#%s`" name))

let token_paste st span =
  report st
    (Diagnostic.error ~label:"a preprocessor operator" span
       "`##` joins tokens in the preprocessor, and there is no preprocessor")

let empty_raw st span =
  report st
    (Diagnostic.error ~label:"must hold a name between the backticks" span
       "empty raw identifier")

let malformed_raw st span =
  report st
    (Diagnostic.error span
       "a raw identifier must be one name: a letter or `_`, then letters, \
        digits and `_`")

let unterminated_raw st span =
  report st
    (Diagnostic.error ~label:"missing closing backtick" span
       "unterminated raw identifier")

let show_char s =
  if String.length s = 1 && (s.[0] < ' ' || s.[0] > '~') then
    Printf.sprintf "\\x%02X" (Char.code s.[0])
  else s

let unexpected_character_label s =
  if s = "\\" then Some "a `\\` must be directly followed by a newline"
  else if String.length s > 1 then
    Some "a name must be ASCII letters, digits and `_`"
  else None

let unexpected_character st span s =
  report st
    (Diagnostic.error ?label:(unexpected_character_label s) span
       (Printf.sprintf "unexpected character `%s`" (show_char s)))

(* Why a number is wrong, given how much of its start is a valid constant,
   and how much of that is not its suffix. *)
let number_problem s ~valid ~body =
  let rest = String.sub s valid (String.length s - valid) in
  let starts prefix =
    String.starts_with ~prefix (String.lowercase_ascii s)
  in
  let rest_starts f = rest <> "" && f rest.[0] in
  let plain_digits =
    String.for_all (fun c -> is_digit c || c = '\'') (String.sub s 0 valid)
  in
  if starts "0x" && valid = 1 then
    "`0x` must be followed by hexadecimal digits"
  else if starts "0b" && valid = 1 then
    "`0b` must be followed by binary digits"
  else if starts "0b" && rest_starts is_digit then
    "a binary constant must hold only the digits `0` and `1`"
  else if starts "0" && plain_digits && rest_starts is_digit then
    "a constant that starts with `0` is octal and must hold only the digits \
     `0` to `7`"
  else if rest_starts (Char.equal '_') then
    "digits are separated with `'`, as in `1'000`"
  else if List.mem rest [ "e"; "E"; "p"; "P" ] then
    "an exponent must have digits"
  else
    Printf.sprintf "`%s` is not a valid suffix"
      (String.sub s body (String.length s - body))

let hex_float_problem =
  "a hexadecimal floating constant must have an exponent, as in `0x1.8p0`"

let invalid_number st span s ~label =
  report st
    (Diagnostic.error ~label span (Printf.sprintf "invalid number `%s`" s))

let ident s =
  match Token.keyword s with Some keyword -> keyword | None -> Token.Ident (Name s)
}

let digit = ['0'-'9']
let nondigit = ['a'-'z' 'A'-'Z' '_']
let ident_char = nondigit | digit
let name = nondigit ident_char*
let hexdigit = ['0'-'9' 'a'-'f' 'A'-'F']
let dseq = digit ('\''? digit)*
let hseq = hexdigit ('\''? hexdigit)*
let hex_prefix = '0' ['x' 'X']
let decimal = ['1'-'9'] ('\''? digit)*
let octal = '0' ('\''? ['0'-'7'])*
let hexadecimal = hex_prefix hseq
let binary = '0' ['b' 'B'] ['0' '1'] ('\''? ['0' '1'])*
let width = ['l' 'L'] | "ll" | "LL" | "wb" | "WB"
let int_suffix = ['u' 'U'] width? | width ['u' 'U']?
let integer = (decimal | octal | hexadecimal | binary) int_suffix?
let sign = ['+' '-']
let exponent = ['e' 'E'] sign? dseq
let bin_exponent = ['p' 'P'] sign? dseq
let fraction = dseq? '.' dseq | dseq '.'
let hex_fraction = hseq? '.' hseq | hseq '.'
let dec_float = fraction exponent? | dseq exponent
let hex_float = hex_prefix (hex_fraction | hseq) bin_exponent
let dec_suffix = ['f' 'l' 'F' 'L'] | "df" | "dd" | "dl" | "DF" | "DD" | "DL"
let floating = dec_float dec_suffix? | hex_float ['f' 'l' 'F' 'L']?
let number = integer | floating
let unsuffixed = decimal | octal | hexadecimal | binary | dec_float | hex_float
let encoding = "u8" | 'u' | 'U' | 'L'
let hash = '#' | "%:"
let utf8_tail = ['\x80'-'\xBF']
let utf8_multi =
    ['\xC0'-'\xDF'] utf8_tail
  | ['\xE0'-'\xEF'] utf8_tail utf8_tail
  | ['\xF0'-'\xF7'] utf8_tail utf8_tail utf8_tail

rule trivia st = parse
  | [' ' '\t' '\r' '\n' '\x0B' '\x0C']+ { trivia st lexbuf }
  | "//" [^ '\n']*
      { comment st (Lexing.lexeme_start lexbuf) (Lexing.lexeme_end lexbuf);
        trivia st lexbuf }
  | "/*"
      { let start = Lexing.lexeme_start lexbuf in
        block_comment st (lexeme_span lexbuf) lexbuf;
        comment st start (Lexing.lexeme_end lexbuf);
        trivia st lexbuf }
  | "" { () }

and block_comment st opener = parse
  | "*/" { () }
  | [^ '*']+ | '*' { block_comment st opener lexbuf }
  | eof { unterminated_block_comment st opener }

and token st = parse
  | integer as s { Tok (Token.Int_const s) }
  | floating as s
      { (* [1..2] is [1], [..], [2]: a final [.] before another [.] is not
           part of the constant. *)
        if String.ends_with ~suffix:"." s && next_char st lexbuf = Some '.' then begin
          retreat lexbuf 1;
          let digits = String.sub s 0 (String.length s - 1) in
          let valid = number_prefix (Lexing.from_string digits) in
          let body = number_body (Lexing.from_string digits) in
          if valid < String.length digits then
            invalid_number st (lexeme_span lexbuf) digits
              ~label:(number_problem digits ~valid ~body);
          Tok (Token.Int_const digits)
        end
        else Tok (Token.Float_const s) }
  | hex_prefix hseq? '.' hseq ident_char* as s
      { invalid_number st (lexeme_span lexbuf) s ~label:hex_float_problem;
        Tok (Token.Float_const s) }
  | number ident_char+ as s
      { let valid = number_prefix (Lexing.from_string s) in
        let body = number_body (Lexing.from_string s) in
        invalid_number st (lexeme_span lexbuf) s
          ~label:(number_problem s ~valid ~body);
        Tok (Token.Int_const s) }
  | '"' { Tok (string st Token.Plain (Lexing.lexeme_start lexbuf) (Lexing.lexeme_end lexbuf) lexbuf) }
  | "c\"" { Tok (string st Token.C_string (Lexing.lexeme_start lexbuf) (Lexing.lexeme_end lexbuf) lexbuf) }
  | "u8\"" { Tok (string st Token.Utf8 (Lexing.lexeme_start lexbuf) (Lexing.lexeme_end lexbuf) lexbuf) }
  | "u\"" { Tok (string st Token.Utf16 (Lexing.lexeme_start lexbuf) (Lexing.lexeme_end lexbuf) lexbuf) }
  | "U\"" { Tok (string st Token.Utf32 (Lexing.lexeme_start lexbuf) (Lexing.lexeme_end lexbuf) lexbuf) }
  | "L\"" { Tok (string st Token.Wide (Lexing.lexeme_start lexbuf) (Lexing.lexeme_end lexbuf) lexbuf) }
  | (('c' encoding | encoding 'c') as prefix) '"'
      { let start = Lexing.lexeme_start lexbuf in
        let body = Lexing.lexeme_end lexbuf in
        undecided_prefix st (Span.make start (body - 1)) prefix;
        Tok (string st Token.C_string start body lexbuf) }
  | encoding? '\''
      { Tok (char st (Lexing.lexeme_start lexbuf) (Lexing.lexeme_end lexbuf) lexbuf) }
  | name as s { Tok (ident s) }
  | '`' { Tok (Token.Ident (raw st (Lexing.lexeme_start lexbuf) lexbuf)) }
  | hash (name as s) { Tok (Token.Macro_name (Name s)) }
  | hash '`' { Tok (Token.Macro_name (raw st (Lexing.lexeme_end lexbuf - 1) lexbuf)) }
  | hash hash { token_paste st (lexeme_span lexbuf); Skip }
  | (hash as h) [' ' '\t']+ (name as s)
      { let start = Lexing.lexeme_start lexbuf in
        spaced_hash st (Span.make start (start + String.length h)) s;
        Tok (Token.Macro_name (Name s)) }
  | hash { lone_hash st (lexeme_span lexbuf); Skip }
  | "?."
      { (* [a?.5:b] keeps its C meaning. *)
        match next_char st lexbuf with
        | Some c when is_digit c -> retreat lexbuf 1; Tok Token.Question
        | Some _ | None -> Tok Token.QuestionDot }
  | "..." { Tok Token.Ellipsis }
  | ".." { Tok Token.DotDot }
  | "<<=" { Tok Token.ShlEq }
  | "->" { Tok Token.Arrow }
  | "++" { Tok Token.PlusPlus }
  | "--" { Tok Token.MinusMinus }
  | "<<" { Tok Token.Shl }
  | "<=" { Tok Token.Le }
  | "==" { Tok Token.EqEq }
  | "!=" { Tok Token.Ne }
  | "&&" { Tok Token.AmpAmp }
  | "||" { Tok Token.BarBar }
  | "::" { Tok Token.ColonColon }
  | "*=" { Tok Token.StarEq }
  | "/=" { Tok Token.SlashEq }
  | "%=" { Tok Token.PercentEq }
  | "+=" { Tok Token.PlusEq }
  | "-=" { Tok Token.MinusEq }
  | "&=" { Tok Token.AmpEq }
  | "^=" { Tok Token.CaretEq }
  | "|=" { Tok Token.BarEq }
  | '[' | "<:" { Tok Token.LBracket }
  | ']' | ":>" { Tok Token.RBracket }
  | '{' | "<%" { Tok Token.LBrace }
  | '}' | "%>" { Tok Token.RBrace }
  | '(' { Tok Token.LParen }
  | ')' { Tok Token.RParen }
  | '.' { Tok Token.Dot }
  | '&' { Tok Token.Amp }
  | '*' { Tok Token.Star }
  | '+' { Tok Token.Plus }
  | '-' { Tok Token.Minus }
  | '~' { Tok Token.Tilde }
  | '!' { Tok Token.Bang }
  | '/' { Tok Token.Slash }
  | '%' { Tok Token.Percent }
  | '<' { Tok Token.Lt }
  | '>' { Tok Token.Gt }
  | '^' { Tok Token.Caret }
  | '|' { Tok Token.Bar }
  | '?' { Tok Token.Question }
  | ':' { Tok Token.Colon }
  | ';' { Tok Token.Semi }
  | '=' { Tok Token.Eq }
  | ',' { Tok Token.Comma }
  | eof { End }
  | utf8_multi | _ as s
      { unexpected_character st (lexeme_span lexbuf) s;
        Skip }

(* The length of the longest valid constant a number starts with. *)
and number_prefix = parse
  | number { Lexing.lexeme_end lexbuf }
  | "" { 0 }

(* The length of a number's digits, without its suffix. *)
and number_body = parse
  | unsuffixed { Lexing.lexeme_end lexbuf }
  | "" { 0 }

and string st prefix start body = parse
  | '"'
      { Token.String
          { prefix; text = text st (Span.make body (Lexing.lexeme_start lexbuf)) } }
  | '\\' [^ '\n'] | [^ '"' '\\' '\n']+ { string st prefix start body lexbuf }
  | ""
      { unterminated_string st (from start lexbuf);
        Token.String { prefix; text = text st (from body lexbuf) } }

and char st start body = parse
  | '\''
      { if Lexing.lexeme_start lexbuf = body then empty_char st (from start lexbuf);
        Token.Char_const (text st (from start lexbuf)) }
  | '\\' [^ '\n'] | [^ '\'' '\\' '\n']+ { char st start body lexbuf }
  | ""
      { unterminated_char st (from start lexbuf);
        Token.Char_const (text st (from start lexbuf)) }

and raw st start = parse
  | (name as s) '`' { Token.Name s }
  | '`'
      { empty_raw st (from start lexbuf);
        Token.Malformed (text st (from start lexbuf)) }
  | [^ '`' '\n']* '`'
      { malformed_raw st (from start lexbuf);
        Token.Malformed (text st (from start lexbuf)) }
  | name as s
      { unterminated_raw st (from start lexbuf);
        Token.Name s }
  | ""
      { unterminated_raw st (from start lexbuf);
        Token.Malformed (text st (from start lexbuf)) }
