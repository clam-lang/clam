# Lexer

The lexer turns the text of a file into tokens, which are its words and signs. It is the first step of the compiler, and the parser reads its result. `Lexer.run` is pure: it takes a string, returns values and never raises.

```
 the text of a file
        |
      Lexer
        |
        +--> tokens        in order, the last one is Eof
        +--> diagnostics   what is wrong in them
        +--> comments      where each one is, for tools
        |
        v
     Parser                takes the tokens, with nothing in between
```

## A small program

A backslash at the end of a line joins the line with the next one, as in C. Here it splits the name `total`:

```c
int total = 8;

int main() {
    return to\
tal >> 3; // 1
}
```

### 1. Lines are joined

`Splice.remove` takes out every backslash that is directly before a newline, together with the newline. This is C23's translation phase 2. It has to come first, as the backslash can be inside a word.

```
source   return to\          text   return total >> 3; // 1
         tal >> 3; // 1
```

It also keeps a table that leads from each place in the joined text back to the source. A source with no backslash is used as it is, with no table.

### 2. The text is cut into tokens

`Scan`, made by ocamllex from `scan.mll`, goes over the joined text. Two of its rules take turns:

```
      +--> trivia    skip white space and comments, note each comment
      |       |
      |       v
      +--- token     read one token
              |
              v
             End     the text is over: add Eof
```

`Scan.token` gives one of three things:

| Result | When |
|---|---|
| `Tok kind` | a token was read |
| `Skip` | a character was reported and dropped, such as a lone `@` |
| `End` | the text is over |

The state of the scanner holds only the text, the diagnostics and the spans of the comments. It knows nothing about the parser.

### 3. Each token gets its place in the source

`Lexer` notes whether a token starts exactly where the one before it ends: its `spacing` is then `Joined`, and otherwise `Spaced`. Then it moves every span of a token, a diagnostic or a comment back to the source, and works out the line and the column of each token there.

These are the tokens of the `return`:

```
span      line:col   spacing   token
33..39    4:4        Spaced    return
40..47    4:11       Spaced    total       7 bytes, with the backslash
48..49    5:4        Spaced    >
49..50    5:5        Joined    >
51..52    5:7        Spaced    3
52..53    5:8        Joined    ;

comment   54..58
```

Lines are counted from 1 and columns from 0, in bytes. A message for people shows the column counted from 1.

## A token keeps the text as it is written

A `Token.t` is `{ kind; span; line; col; spacing }`. What a number or a string stands for is not worked out here:

| Written | Kind |
|---|---|
| `0x1Fu` | `Int_const "0x1Fu"` |
| `1.5e-3` | `Float_const "1.5e-3"` |
| `u8"a\n"` | `String { prefix = Utf8; text }`, where the text is `a`, a backslash and `n` |
| `'x'` | `Char_const { prefix = Plain; text = "x" }` |
| `count` | `Ident (Name "count")` |
| `while` | `While` |
| `#name` | `Macro_name (Name "name")` |

The text of a string is what is between its quotes. Escapes are neither decoded nor checked. The phase that needs the value of a literal decodes it.

## Every keyword of C23 is a token of its own

That includes the ones that the parser rejects, such as `typedef`, `goto` and `_Atomic`. The parser can then name them in its message, and say what to write in place of a `typedef` or a `goto`. Clam adds `defer`, `loop`, `module`, `type` and `using`.

Another spelling of a keyword gives the same kind: `_Bool` is `bool`, and `_Alignas` is `alignas`. So do the digraphs:

| Digraph | `<:` | `:>` | `<%` | `%>` | `%:` |
|---|---|---|---|---|---|
| Same as | `[` | `]` | `{` | `}` | `#` |

## A word in backticks is always a name

This is a raw identifier. It lets a program use a name that is a keyword in Clam:

| Written | Token | Error |
|---|---|---|
| `` `type` `` | `Ident (Name "type")` | none |
| `` `count` `` | `Ident (Name "count")`, as without the backticks | none |
| `` `a b` `` | `Ident (Malformed written)` | `invalid raw identifier` |
| two backticks with nothing between | `Ident (Malformed written)` | `empty raw identifier` |
| a backtick, then `count`, and no closing backtick | `Ident (Name "count")` | `unterminated raw identifier` |
| a backtick, then no name and no closing backtick | `Ident (Malformed written)` | `unterminated raw identifier` |

`Malformed` holds the text as it was written, backticks included. It is still a token where a name goes, so the parser has nothing more to report. No name is made up for it.

## `#name` is one token

`#` starts no directive, as Clam has no preprocessor. It is the first character of the name of a macro. The name can be a keyword, as in `#if`, or a raw identifier.

| Written | Token | Error |
|---|---|---|
| `#include` | `Macro_name (Name "include")` | none |
| `` #`a b` `` | `Macro_name (Malformed written)` | `invalid raw identifier` |
| `# include` | `Macro_name (Name "include")` | ``unexpected white space between `#` and the name of a macro`` |
| `#` alone | none | ``expected the name of a macro after `#` `` |
| `a ## b` | `a` and `b` | ``preprocessor operator `##` is not supported`` |

In the third row there are only spaces or tabs between the two, on one line. The token is made as if the space were not there, so the parser reads on.

## Where the tokens are not those of C

### `>` is always one token

`>>`, `>=` and `>>=` are not tokens. In `Vec<Vec<int>> v;` each `>` closes a list, and in `a >> 1` the two are a shift. The lexer cannot know which it is.

So it gives two `>` and says that the second one is `Joined`. The parser puts them together where it reads an expression (see "`>>` is put together in an expression" in [parser.md](parser.md)). `<<`, `<=` and `<<=` are tokens, as no list is closed with `<`.

This line has both a `>` that closes a list and a `..`. A `^` is before each token that is `Joined`:

```
source   Vec<int>> x = 1..2; // hi
tokens   Vec ^< ^int ^> ^> x = 1 ^.. ^2 ^; Eof
comment  20..25
```

### A number is a valid constant or an error

C first reads a "preprocessing number", which can be almost anything that starts with a digit. Clam has none. A number is the longest valid C23 constant. If letters or digits follow it directly, the whole run is one invalid number:

```c
int x = 1_000;
```

```
error: invalid number `1_000`
    ┌─ main.clm:1:9
  1 │  int x = 1_000;
    │          ^^^^^ digits are separated with `'`, as in `1'000`
```

### `1..2` is a range

`1.` is a floating constant in C, so the longest match would be `1.` and then `.2`. A constant gives back a final `.` when another one follows. The tokens are `1`, `..` and `2`, as in the slice `xs[1..2]`. `1.` alone is still a `Float_const`.

### `c` with another prefix is not decided

`c"text"` is a C string. `SPEC.md` does not say what `cu8"text"` is, so it is reported. It is then read as a `c` string, to go on with.

## One mistake gives one message

After an error the lexer still returns a token where it can. The parser then finds what it expects, and mostly says nothing about the same mistake.

| Written | Token |
|---|---|
| `"a`, with no closing quote | a `String` with the rest of the line |
| `1_000` | `Int_const "1_000"` |
| `@` | none: it is dropped, and the next token is not `Joined` to the one before |

Some mistakes still give a second message, from the parser:

- In `int x = "a;` the `;` is a part of the string, so it is missing after it.
- In `x = a ## b;` the `##` is dropped, and `a b` is no expression.

Each message is built in one helper at the top of `scan.mll`, so the same mistake always reads the same.

## Not done

- Identifiers are ASCII only. C23's Unicode identifiers, and universal character names in identifiers, are reported as unexpected characters.
- Escape sequences are not checked here.

## Where to look

1. `lib/token/token_intf.ml`: every kind of token.
2. `lib/lexer/lexer.mli`: the result, and the steps on another example.
3. `lib/lexer/splice.mli`: how lines are joined and spans go back to the source.
4. `lib/lexer/scan.mll`: the rules. `trivia` and `token` are the two to start from.
5. `lib/lexer/test/lexer_test.ml`: tokens and messages of the forms above.
