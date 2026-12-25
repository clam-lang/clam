module Types = struct
  type string_prefix =
    | Plain  (** ["..."] *)
    | C_string  (** [c"..."] *)
    | Utf8  (** [u8"..."] *)
    | Utf16  (** [u"..."] *)
    | Utf32  (** [U"..."] *)
    | Wide  (** [L"..."] *)

  (** What is written where a name goes. *)
  type name =
    | Name of string  (** without the backticks of a raw identifier *)
    | Malformed of string
        (** a raw identifier that holds no name, as it is written; the lexer has
            reported it *)

  type kind =
    | Ident of name
    | Int_const of string  (** as written, with its prefix and suffix *)
    | Float_const of string  (** as written, with its suffix *)
    | Char_const of string  (** as written, with its prefix and quotes *)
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
    | Fallthrough
    | Module
    | Type
    | Using
    | As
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
        (** [>>], [>=] and [>>=] are not tokens: they are [Gt] and [Eq] tokens
            that are [Joined] *)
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

  (** Whether a token starts where the one before it ends. *)
  type spacing =
    | Joined
    | Spaced  (** white space or a comment comes first, or nothing does *)

  type t = {
    kind : kind;
    span : Source.Span.t;
    line : int;  (** from 1 *)
    col : int;  (** in bytes, from 0 *)
    spacing : spacing;
  }
end

module type S = sig
  include module type of struct
    include Types
  end

  val to_string : kind -> string
  (** A token's text; for a name, the name itself, without the backticks of a
      raw identifier. A malformed raw identifier is given as it is written. *)

  val pp_kind : Format.formatter -> kind -> unit
  (** Prints what [to_string] gives. *)

  val name : t -> string option
  (** The name an [Ident] holds. [None] for a malformed one, which has been
      reported, and for any other token. *)

  val spell_name : string -> string
  (** A name as it is written: in backticks, as a raw identifier, when it is a
      keyword. *)

  val spelling : kind -> string
  (** How a token is written: [to_string], except that a name that is a keyword
      is in backticks, as a raw identifier: [`type`]. *)

  val pp_spelling : Format.formatter -> kind -> unit
  (** Prints what [spelling] gives. *)

  val keyword : string -> kind option
  (** The keyword a word is, by any of its C23 spellings: [_Bool] is [Bool]. *)

  val classify : kind -> token_class
  (** Every kind has a class: a new kind is a compile error here until it is
      given one. *)

  val is_keyword : kind -> bool

  val is_keyword_name : kind -> bool
  (** Whether a token is a name spelled as a keyword, which only a raw
      identifier can be: [`type`]. *)

  val prefix_to_string : string_prefix -> string
  val pp_string_prefix : Format.formatter -> string_prefix -> unit
  val eof : line:int -> col:int -> int -> t
end
