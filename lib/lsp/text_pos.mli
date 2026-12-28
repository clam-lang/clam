(** Converts between places in a text as the compiler has them and as an editor
    has them.

    For the compiler a place is an offset: the number of bytes before it. For an
    editor it is a line and a character in it, both from 0. What counts as one
    character is agreed on when the editor connects:

    {v
    in the text       bytes, and Utf8    Utf16
    ----------------  -----------------  -----
    a                 1                  1
    e with an accent  2                  1
    an emoji          4                  2
    v}

    So in a line with an emoji in it, what comes after it has a character that
    is larger by 4 with [Utf8], and by 2 with [Utf16]. *)

(** What an editor counts as one character: a byte, or a UTF-16 code unit. *)
type encoding = Utf8 | Utf16

type t
(** A text, ready to convert places in it. *)

val make : encoding -> string -> t
(** [make encoding text] converts places in [text]. *)

val encoding : t -> encoding

val offset : t -> Linol.Lsp.Types.Position.t -> int
(** [offset t position] is the offset of [position]. A character past the end of
    its line is the end of the line, and a line past the last one is the end of
    the text. *)

val range : t -> Source.Span.t -> Linol.Lsp.Types.Range.t
(** [range t span] is the positions where [span] starts and stops. *)
