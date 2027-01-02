(** The files that the editor has open and the folders of its workspace, with
    the names that the editor has for them. The server makes one for each
    request, and for each sweep of checks.

    The compiler knows a file by its canonical path, without symbolic links. The
    editor knows it by the URI that it opened it with, or finds it in one of its
    folders, and takes another path to the same file for another file. {!uri_of}
    goes from the first to the second:

    {v
    on disk        /home/me/link -> /home/me/real
    the folder     file:///home/me/link
    open           file:///home/me/link/main.clm

    canonical path               uri_of
    /home/me/real/main.clm       file:///home/me/link/main.clm     it is open
    /home/me/real/lib/a.clm      file:///home/me/link/lib/a.clm    in the folder
    /usr/include/stdlib.h        file:///usr/include/stdlib.h      in no folder
    v} *)

type open_file = { uri : Linol.Lsp.Types.DocumentUri.t; text : string }
(** A file as the editor has it, saved or not. *)

type t

val make : folders:Path.t list -> open_file list -> t
(** [make ~folders open_files] is what the editor has: [folders], by the paths
    that it gave, and [open_files]. Links are followed the first time that
    {!uri_of} needs it. So only the domain of the checks can call {!uri_of}, as
    two domains cannot force one lazy value at once. *)

val folders : t -> Path.t list
val open_files : t -> open_file list

val uri_of : t -> Path.t -> Linol.Lsp.Types.DocumentUri.t
(** [uri_of t path] is the URI to send for the file at [path], which can be any
    path to it:

    - For an open file it is the one that the editor gave.
    - For another file in one of the folders, it is made from the path of the
      folder, as the editor gave it, and the canonical path of the file from
      there. If the file is in several folders, as when one is in another, the
      innermost counts. If two folders are the same directory, the first does.
    - For any other file it is made from the canonical path.

    A file is in a folder if its canonical path is in that of the folder. So a
    file that a link in a folder leads to, outside of all folders, is in none.
*)

(** {1 The paths of URIs} *)

val path_of_uri : Linol.Lsp.Types.DocumentUri.t -> Path.t
(** [path_of_uri uri] is the path of the file at [uri], as the editor has it,
    with its links. *)

val canonical : Path.t -> Path.t
(** [canonical path] is [path] without symbolic links, or [path] itself if its
    directory does not exist. The file does not have to. *)

val canonical_path : Linol.Lsp.Types.DocumentUri.t -> Path.t
(** [canonical_path uri] is the {!canonical} path of the file at [uri], as in
    {!Document.files_read}. *)
