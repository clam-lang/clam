(** The tokens of a source text. [Lexer] makes them, and the parser puts them in
    a tree. They keep the text as it is written, so that nothing is lost: what a
    number or a string stands for is worked out when it is checked.

    These are the tokens of `auto xs = c"a\n";`:

    {v
    text       kind                                              spacing
    auto       Auto                                              Spaced
    xs         Ident (Name "xs")                                 Spaced
    =          Eq                                                Spaced
    c"a\n"     String { prefix = C_string; text = "a\\n" }       Spaced
    ;          Semi                                              Joined
               Eof                                               Spaced
    v}

    The text of the string has a backslash and an `n`, and not a newline.

    {1 Keywords as names}

    A word in backticks is a name and never a keyword, as in Rust's raw
    identifiers. It is the same token as the word without them if that is no
    keyword:

    {v
    type       Type
    `type`     Ident (Name "type")
    count      Ident (Name "count")
    `count`    Ident (Name "count")
    v} *)

module Types = struct
  (** What is before the quote of a string or a character constant. *)
  type string_prefix =
    | Plain  (** ["..."] *)
    | C_string  (** [c"..."] *)
    | Utf8  (** [u8"..."] *)
    | Utf16  (** [u"..."] *)
    | Utf32  (** [U"..."] *)
    | Wide  (** [L"..."] *)

  (** What is written where a name goes, as after a type or a `#`. *)
  type name =
    | Name of string  (** without the backticks of a raw identifier *)
    | Malformed of string
        (** a raw identifier that holds no name, as `a b` in backticks, with its
            text as it is written. The lexer has reported it, so nothing later
            has to. *)

  (** Which token it is, with its text if the kind doesn't give that. The
      keywords come first, and then the signs. *)
  type kind =
    | Ident of name
    | Int_const of string
        (** as written, with its prefix and suffix: `0x1Fu` is
            [Int_const "0x1Fu"] *)
    | Float_const of string  (** as written, with its suffix: `1.5e-3f` *)
    | Char_const of { prefix : string_prefix; text : string }
        (** [text] is what is written between the quotes, as for [String], and
            [prefix] is never [C_string] *)
    | String of { prefix : string_prefix; text : string }
        (** [text] is what is written between the quotes, escapes not decoded *)
    | Macro_name of name  (** [#name], without the [#] *)
    | Alignas
    | Alignof
    | Auto
    | Bool
    | Break
    | Case
    | Char
    | Const
    | Constexpr
    | Continue
    | Default
    | Do
    | Double
    | Else
    | Enum
    | Extern
    | False
    | Float
    | For
    | Goto
    | If
    | Inline
    | Int
    | Long
    | Nullptr
    | Register
    | Restrict
    | Return
    | Short
    | Signed
    | Sizeof
    | Static
    | Static_assert
    | Struct
    | Switch
    | Thread_local
    | True
    | Typedef
    | Typeof
    | Typeof_unqual
    | Union
    | Unsigned
    | Void
    | Volatile
    | While
    | Atomic
    | Bitint
    | Complex
    | Decimal128
    | Decimal32
    | Decimal64
    | Generic
    | Imaginary
    | Noreturn
    | Defer
    | Loop
    | Module
    | Type
    | Using
    | LBracket
    | RBracket
    | LParen
    | RParen
    | LBrace
    | RBrace
    | Dot
    | DotDot
    | Ellipsis
    | Arrow
    | PlusPlus
    | MinusMinus
    | Amp
    | Star
    | Plus
    | Minus
    | Tilde
    | Bang
    | Slash
    | Percent
    | Shl
    | Lt
    | Gt
        (** `>>`, `>=` and `>>=` are not tokens. They are [Gt] and [Eq] tokens
            that are [Joined], since in `Vec<Vec<int>>` the two `>` close two
            lists. *)
    | Le
    | EqEq
    | Ne
    | Caret
    | Bar
    | AmpAmp
    | BarBar
    | Question
    | QuestionQuestion
    | Colon
    | ColonColon
    | Semi
    | Eq
    | StarEq
    | SlashEq
    | PercentEq
    | PlusEq
    | MinusEq
    | ShlEq
    | AmpEq
    | CaretEq
    | BarEq
    | Comma
    | Eof

  (** What a keyword is for, as far as the parser asks. *)
  type keyword_class =
    | Storage_specifier
        (** a keyword of a declaration that comes before its type: [static],
            [extern], [constexpr], [auto], [thread_local], [register], [inline],
            [_Noreturn] *)
    | Type_qualifier  (** [const], [volatile], [restrict] *)
    | Other_keyword

  (** What a token is, for the questions that do not depend on which one of its
      class it is. *)
  type token_class =
    | Name_token
    | Constant_token  (** a number, a character constant or a string *)
    | Macro_token
    | Keyword_token of keyword_class
    | Punctuator_token
    | End_token

  (** Whether a token starts right where the one before it ends. The parser asks
      for this to read a shift: `a >> b` is one, and `a > > b` is an error. *)
  type spacing =
    | Joined
    | Spaced
        (** white space or a comment comes before it, or it is the first token,
            or [Eof] *)

  type t = {
    kind : kind;
    span : Source.Span.t;
    line : int;  (** that it starts on, from 1 *)
    col : int;  (** that it starts at, in bytes, from 0 *)
    spacing : spacing;
  }
end

module type S = sig
  include module type of struct
    include Types
  end

  val to_string : kind -> string
  (** [to_string kind] is the token's text. For a name it is the name itself,
      without the backticks of a raw identifier. A malformed raw identifier is
      given as it is written, and [Eof] as [EOF]. *)

  val pp_kind : Format.formatter -> kind -> unit
  (** Prints what {!to_string} gives. *)

  val name : t -> string option
  (** [name token] is the name that an [Ident] holds. It is [None] for a
      malformed one, which has been reported, and for any other token. *)

  val spell_name : string -> string
  (** [spell_name name] is [name] as a program has to write it: in backticks if
      it is a keyword, as `type` is, and as it is if not. *)

  val pp_spelling : Format.formatter -> kind -> unit
  (** Prints how a token is written. It is what {!to_string} gives, except that
      a name is given by {!spell_name}: [Ident (Name "type")] is [`type`], and
      the keyword [Type] is [type]. *)

  val keyword : string -> kind option
  (** [keyword word] is the keyword that [word] is, or [None]. C23 has two
      spellings for some, and both give the same one: [bool] and [_Bool] are
      [Bool]. *)

  val classify : kind -> token_class
  (** [classify kind] is the class of [kind]. Every kind has one: a new kind is
      a compile error here until it is given one. *)

  val is_keyword : kind -> bool

  val is_keyword_name : kind -> bool
  (** [is_keyword_name kind] is whether [kind] is a name that is spelled as a
      keyword, which only a raw identifier can be: it is true of
      [Ident (Name "type")], and not of the keyword [Type]. *)
end
