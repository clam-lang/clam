(** An open file, checked. What it includes is read from the other open files,
    or else from disk. *)

type open_file = { uri : Linol.Lsp.Types.DocumentUri.t; text : string }

type t = {
  uri : Linol.Lsp.Types.DocumentUri.t;
  positions : Text_pos.t;
  analysis : (Driver.analysis, Driver.failure) result;
  open_files : open_file list;  (** when it was checked *)
}

val analyse : Text_pos.encoding -> open_files:open_file list -> open_file -> t

val implementation : t -> Driver.file -> Driver.file option
(** The [.clm] of a [.clmi] that the file includes, read when this is called.
    [None] if there is none. *)

val uri_of : t -> Path.t -> Linol.Lsp.Types.DocumentUri.t
(** The URI of a file that was read: the client's own if it is open, or else
    that of the canonical path. *)
