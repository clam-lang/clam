(* Finds the tokens of a text whose lines are joined already ([Splice]). [Lexer]
   calls two of the rules here in turn, until [token] gives [End]:

     trivia    goes past white space and comments, and notes each comment
     token     reads one token

   The other rules read a part of a token. [block_comment], [string], [char] and
   [raw] go on after an opening quote or sign until the closing one. The others
   measure how much of a wrong number is right, for its message. *)
{
open Source

type state = {
  src : string;
  diagnostics : Diagnostics.t;
  mutable comments : Span.t list;  (** newest first *)
}

(* What [token] found. [Skip] is for something that it reported and that no
   token stands for, such as a lone [#]. *)
type scanned = Tok of Token.kind | Skip | End

let report st = Diagnostics.report st.diagnostics
let comment st start stop = st.comments <- Span.make start stop :: st.comments

let lexeme_start lexbuf = Offset.of_int (Lexing.lexeme_start lexbuf)
let lexeme_end lexbuf = Offset.of_int (Lexing.lexeme_end lexbuf)
let lexeme_span lexbuf = Span.make (lexeme_start lexbuf) (lexeme_end lexbuf)

(* From [start] to the end of what was read last. *)
let from start lexbuf = Span.make start (lexeme_end lexbuf)
let text st span = Span.text st.src span

(* Gives back the last [n] characters, so that they are read again. *)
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
    (Diagnostic.error ~label:"missing closing `*/`" span
       "unterminated block comment")

let unterminated_string st span =
  report st
    (Diagnostic.error ~label:"missing closing `\"`"
       ~notes:[ Note "a string literal must end on the line it starts on" ]
       span "unterminated string literal")

let unterminated_char st span =
  report st
    (Diagnostic.error ~label:"missing closing `'`"
       ~notes:[ Note "a character constant must end on the line it starts on" ]
       span "unterminated character constant")

let empty_char st span =
  report st
    (Diagnostic.error ~label:"expected a character" span
       "empty character constant")

(* [c] together with the prefix of another encoding, as in [cu8"text"]. *)
let undecided_prefix st span prefix =
  let other = prefix |> String.split_on_char 'c' |> String.concat "" in
  report st
    (Diagnostic.error
       ~label:"unsupported prefix"
       ~notes:
         [
           Diagnostic.undecided;
           Help (Format.asprintf "use `c\"...\"` or `%s\"...\"`" other);
         ]
       span
       (Format.asprintf "unsupported string prefix `%s`" prefix))

let lone_hash st span =
  report st
    (Diagnostic.error ~label:"no name after this `#`" span
       "expected the name of a macro after `#`")

let spaced_hash st span name =
  report st
    (Diagnostic.error ~label:"white space after this `#`"
       ~notes:[ Help (Format.asprintf "write `#%s`" name) ]
       span "unexpected white space between `#` and the name of a macro")

let token_paste st span =
  report st
    (Diagnostic.error ~label:"there is no preprocessor" span
       "preprocessor operator `##` is not supported")

let empty_raw st span =
  report st
    (Diagnostic.error ~label:"expected a name between the backticks" span
       "empty raw identifier")

let malformed_raw st span =
  report st
    (Diagnostic.error
       ~label:"expected a letter or `_`, then letters, digits, and `_`" span
       "invalid raw identifier")

let unterminated_raw st span =
  report st
    (Diagnostic.error ~label:"missing closing backtick" span
       "unterminated raw identifier")

(* A character for a message: a byte that is not printable is given by its
   number, as [\x00]. *)
let show_char s =
  if String.length s = 1 && (s.[0] < ' ' || s.[0] > '~') then
    Format.asprintf "\\x%02X" (Char.code s.[0])
  else s

let unexpected_character_label s =
  if s = "\\" then Some "expected a newline after this `\\`"
  else if String.length s > 1 then
    Some "names can only have ASCII letters, digits, and `_`"
  else None

let unexpected_character st span s =
  report st
    (Diagnostic.error ?label:(unexpected_character_label s) span
       (Format.asprintf "unexpected character `%s`" (show_char s)))

(* Why a number is wrong. [valid] is the length of the longest valid constant
   that it starts with, and [body] is that of its digits, without a suffix:

     number    valid              body             the problem
     1_000     1  (1)             1  (1)           digits are separated with '
     0b102     4  (0b10)          4  (0b10)        invalid digit
     1e        1  (1)             1  (1)           no digit in the exponent
     10uu      3  (10u)           2  (10)          invalid suffix [uu]

   The suffix is all that follows [body], and not only what follows [valid], so
   that the message shows it as it is written. *)
let number_problem s ~valid ~body =
  let rest = String.drop valid s in
  let starts prefix =
    s |> String.lowercase_ascii |> String.starts_with ~prefix
  in
  let rest_is_exponent =
    match rest with "e" | "E" | "p" | "P" -> true | _ -> false
  in
  let rest_starts f = rest <> "" && f rest.[0] in
  let plain_digits =
    s |> String.take valid |> String.for_all (fun c -> is_digit c || c = '\'')
  in
  if starts "0x" && valid = 1 then
    "expected hexadecimal digits after `0x`"
  else if starts "0b" && valid = 1 then
    "expected binary digits after `0b`"
  else if starts "0b" && rest_starts is_digit then
    "invalid digit for a binary constant"
  else if starts "0" && plain_digits && rest_starts is_digit then
    "invalid digit for a constant that starts with `0`, which is octal"
  else if rest_starts (Char.equal '_') then
    "digits are separated with `'`, as in `1'000`"
  else if rest_is_exponent then
    "expected at least one digit in the exponent"
  else
    Format.asprintf "invalid suffix `%s`"
      (String.drop body s)

let hex_float_problem =
  "expected an exponent, as in `0x1.8p0`"

let invalid_number st span s ~label =
  report st
    (Diagnostic.error ~label span (Format.asprintf "invalid number `%s`" s))

(* A word as a keyword, if it is one, or as a name. *)
let ident s =
  match Token.keyword s with Some keyword -> keyword | None -> Token.Ident (Name s)
}

(* The names of C23's grammar for constants (6.4.4). [dseq] and [hseq] are
   digits that a single quote can separate, as in 1'000. *)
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
(* A number without a suffix, for [number_body]. *)
let unsuffixed = decimal | octal | hexadecimal | binary | dec_float | hex_float
let encoding = "u8" | 'u' | 'U' | 'L'
let hash = '#' | "%:"
let utf8_tail = ['\x80'-'\xBF']
let utf8_multi =
    ['\xC0'-'\xDF'] utf8_tail
  | ['\xE0'-'\xEF'] utf8_tail utf8_tail
  | ['\xF0'-'\xF7'] utf8_tail utf8_tail utf8_tail

(* Goes past white space and comments, however many follow each other. *)
rule trivia st = parse
  | [' ' '\t' '\r' '\n' '\x0B' '\x0C']+ { trivia st lexbuf }
  | "//" [^ '\n']*
      { comment st (lexeme_start lexbuf) (lexeme_end lexbuf);
        trivia st lexbuf }
  | "/*"
      { let start = lexeme_start lexbuf in
        block_comment st (lexeme_span lexbuf) lexbuf;
        comment st start (lexeme_end lexbuf);
        trivia st lexbuf }
  | "" { () }

(* The rest of a comment, after its opening, whose span is [opener]. It has no
   comments in it, as in C: the first closing sign ends it. *)
and block_comment st opener = parse
  | "*/" { () }
  | [^ '*']+ | '*' { block_comment st opener lexbuf }
  | eof { unterminated_block_comment st opener }

(* One token. Of the cases that match, ocamllex takes the one with the longest
   text, and the first of those. So [<<=] is one token, and [1e] is one wrong
   number and not a [1] and a name: the case for a number with letters after it
   is longer. *)
and token st = parse
  | integer as s { Tok (Token.Int_const s) }
  | floating as s
      { (* [1..2] is [1], [..], [2]: a final [.] before another [.] is not
           part of the constant. *)
        if String.ends_with ~suffix:"." s && next_char st lexbuf = Some '.' then begin
          retreat lexbuf 1;
          let digits = String.take (String.length s - 1) s in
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
  | '"' { Tok (string st Token.Plain (lexeme_span lexbuf) lexbuf) }
  | "c\"" { Tok (string st Token.C_string (lexeme_span lexbuf) lexbuf) }
  | "u8\"" { Tok (string st Token.Utf8 (lexeme_span lexbuf) lexbuf) }
  | "u\"" { Tok (string st Token.Utf16 (lexeme_span lexbuf) lexbuf) }
  | "U\"" { Tok (string st Token.Utf32 (lexeme_span lexbuf) lexbuf) }
  | "L\"" { Tok (string st Token.Wide (lexeme_span lexbuf) lexbuf) }
  | (('c' encoding | encoding 'c') as prefix) '"'
      { let start = lexeme_start lexbuf in
        undecided_prefix st (Span.make start (Offset.add start (String.length prefix))) prefix;
        Tok (string st Token.C_string (lexeme_span lexbuf) lexbuf) }
  | '\'' { Tok (char st Token.Plain (lexeme_span lexbuf) lexbuf) }
  | "u8'" { Tok (char st Token.Utf8 (lexeme_span lexbuf) lexbuf) }
  | "u'" { Tok (char st Token.Utf16 (lexeme_span lexbuf) lexbuf) }
  | "U'" { Tok (char st Token.Utf32 (lexeme_span lexbuf) lexbuf) }
  | "L'" { Tok (char st Token.Wide (lexeme_span lexbuf) lexbuf) }
  | name as s { Tok (ident s) }
  | '`' { Tok (Token.Ident (raw st (lexeme_start lexbuf) lexbuf)) }
  | hash (name as s) { Tok (Token.Macro_name (Name s)) }
  | hash '`' { Tok (Token.Macro_name (raw st (Offset.add (lexeme_end lexbuf) (-1)) lexbuf)) }
  | hash hash { token_paste st (lexeme_span lexbuf); Skip }
  | (hash as h) [' ' '\t']+ (name as s)
      { let start = lexeme_start lexbuf in
        spaced_hash st (Span.make start (Offset.add start (String.length h))) s;
        Tok (Token.Macro_name (Name s)) }
  | hash { lone_hash st (lexeme_span lexbuf); Skip }
  | "??" { Tok Token.QuestionQuestion }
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

(* The rest of a string, after its opening quote. [opening] is the span of the
   prefix and that quote. A string that does not end on its line is reported,
   and its text is the rest of the line. A backslash keeps the character after
   it, so that an escaped quote doesn't end the string. *)
and string st prefix opening = parse
  | '"'
      { Token.String
          { prefix; text = text st (Span.make opening.Span.stop (lexeme_start lexbuf)) } }
  | '\\' [^ '\n'] | [^ '"' '\\' '\n']+ { string st prefix opening lexbuf }
  | ""
      { unterminated_string st (from opening.Span.start lexbuf);
        Token.String { prefix; text = text st (from opening.Span.stop lexbuf) } }

(* The rest of a character constant, as [string] reads that of a string. *)
and char st prefix opening = parse
  | '\''
      { if Offset.equal (lexeme_start lexbuf) opening.Span.stop then
          empty_char st (from opening.Span.start lexbuf);
        Token.Char_const
          { prefix; text = text st (Span.make opening.Span.stop (lexeme_start lexbuf)) } }
  | '\\' [^ '\n'] | [^ '\'' '\\' '\n']+ { char st prefix opening lexbuf }
  | ""
      { unterminated_char st (from opening.Span.start lexbuf);
        Token.Char_const { prefix; text = text st (from opening.Span.stop lexbuf) } }

(* The rest of a raw identifier, after its opening backtick, which is at
   [start]. One with no closing backtick is still a name if it starts with
   one. *)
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
