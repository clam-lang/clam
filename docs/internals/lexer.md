# Lexer

`Lexer.run : string -> result` turns a source text into tokens, diagnostics and comment spans. It is pure and never raises. There is no pass between it and the parser.

## Steps

1. `Splice.remove` deletes every backslash-newline (C23 translation phase 2) and keeps a table from offsets in the spliced text back to the source. A source with no backslash is used as it is.
2. `Scan` (ocamllex, `scan.mll`) runs over the spliced text. `Scan.trivia` skips white space and comments and records each comment's span. `Scan.token` returns one token kind, `Skip` after a character it reported and dropped, or `End`. Its state record holds only the text, the diagnostics and the comment spans.
3. `Lexer` gives each token its `spacing`, then maps every span (tokens, diagnostics, comments) back to the source and works out each token's line and column there.

The token list always ends with `Eof`.

## Tokens

`Token.t` is `{ kind; span; line; col; spacing }`. `line` starts at 1 and `col` at 0, in bytes.

- Constants keep their text as written: `Int_const "0x1Fu"`, `Float_const "1.5e-3"`, `Char_const "u8'a'"`. A string is `String { prefix; text }` with the text between the quotes. Escapes are not decoded or checked here.
- A name is `Ident (Name s)`. A raw identifier is an `Ident` holding the word between the backticks, so `` `type` `` is `Ident (Name "type")` and never the keyword. A raw identifier that holds no name (nothing between the backticks, something that is not one name, or no name and no closing backtick) is reported and is `Ident (Malformed written)`, with its text as written: it is still a token where a name goes, so the parser reports nothing more, and no name is made up for it. An unterminated one that does hold a name keeps the name.
- Every C23 keyword is a kind, including the ones the parser rejects (`typedef`, `goto`, `_Atomic`, ...), plus `defer`, `fallthrough`, `module`, `type` and the reserved `as`. The alternative spellings (`_Bool`, `_Alignas`, ...) give the same kind.
- `#name` is `Macro_name (Name "name")`, and `` #`a b` `` is `Macro_name (Malformed ...)`. The name can be a keyword (`#if`). A `#` with no name directly after it is an error. When only spaces or tabs are between a `#` and a name on its line, that is reported once and the token is still the `Macro_name`, so the parser reads on as if the space were not there. `##` is reported as one mistake.
- The digraphs `<:` `:>` `<%` `%>` `%:` give the same kinds as `[` `]` `{` `}` `#`.

## Rules that differ from C

- `>` is always one `Gt` token. `>>`, `>=` and `>>=` are not tokens. `spacing` is `Joined` when a token starts exactly where the one before it ends, and the parser joins `Gt` and `Eq` tokens on that. This is what lets `Vec<Vec<int>>` close two lists.
- There are no pp-numbers. A number is the longest valid C23 constant; if letters or digits follow it directly, the whole run is one invalid number.
- A floating constant gives back a final `.` when another `.` follows, so `1..2` is `1`, `..`, `2`.
- `?.` gives back its `.` when a digit follows, so `a?.5:b` is `a`, `?`, `.5`, `:`, `b`.
- `c` together with another string prefix (`cu8"..."`) is not decided in the spec. It is reported and lexed as a `c` string.

## Example

```
Vec<int>> x = 1..2; // hi
```

gives, with `^` marking a `Joined` token:

```
Vec ^< ^int ^> ^> x = 1 ^.. ^2 ^; EOF
```

and one comment span, `20..25`.

## Diagnostics

Each message is built by one helper at the top of `scan.mll`. After an error the scanner still returns a token where it can (an unterminated string is a `String` up to the end of the line), so the parser sees one mistake, not several.

## Not done

- Identifiers are ASCII only. C23's Unicode identifiers and universal character names in identifiers are reported as unexpected characters.
- Escape sequences are not validated. The phase that needs a literal's value decodes them.
