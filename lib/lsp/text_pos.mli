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

    So if a line starts with an emoji, what comes right after it is at character
    4 with [Utf8], and at character 2 with [Utf16]. *)

(** What an editor counts as one character: a byte, or a UTF-16 code unit. *)
type encoding = Utf8 | Utf16

type t
(** A text, ready to convert places in it. *)

val make : encoding -> string -> t
(** [make encoding text] converts places in [text]. *)

val encoding : t -> encoding

val offset : t -> Linol.Lsp.Types.Position.t -> Source.Offset.t
(** [offset t position] is the offset of [position]. A character past the end of
    its line is the end of the line, and a line past the last one is the end of
    the text. *)

val line : t -> Source.Offset.t -> int
(** [line t offset] is the line of [offset]. *)

val length : t -> Source.Span.t -> int
(** [length t span] is how many characters [span] has. It reads only the bytes
    of [span], where {!range} reads the lines up to it from their start. *)

val range : t -> Source.Span.t -> Linol.Lsp.Types.Range.t
(** [range t span] is the positions where [span] starts and stops. *)
