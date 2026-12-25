(** Converts between offsets and the positions of LSP, whose [character] counts
    bytes or UTF-16 code units, as the client and the server agreed. *)

type encoding = Utf8 | Utf16
type t

val make : encoding -> string -> t
val encoding : t -> encoding
val offset : t -> Linol.Lsp.Types.Position.t -> int
val range : t -> Source.Span.t -> Linol.Lsp.Types.Range.t
