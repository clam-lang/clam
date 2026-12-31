(** The language server: what an editor starts to show the errors of Clam files
    and to go from a name to its definition.

    The editor and the server send messages to each other, as the Language
    Server Protocol (LSP) has them. This is a session:

    {v
    editor                                server
    ------------------------------------  ----------------------------------
    initialize                       -->
                                     <--  what the server can do
    didOpen main.clm, with its text  -->  the files are stale
    didChange main.clm, a new text   -->  still stale: one check is enough
                                          checks each open file, main.clm
                                     <--  first, on a domain of its own
                                          (Background), and sends the
                                          diagnostics of each
    hover, at a line and a column    -->  waits for that check, then
                                     <--  Hover.at: int sum(...)
    definition, at a place           -->  Definition.at
                                     <--  shape.clm, line 1
    exit                             -->
    v}

    A change in one open file can break any other that includes it, so all of
    them are checked. The same happens when a [.clm], a [.clmi] or a [.h]
    changes on disk, if the editor can say so.

    Messages are read while a check runs. Changes that come meanwhile are
    checked together after it, and a request about a file waits until that file
    is checked since the request came. A request about a file that has changed
    since it was sent gets the error [ContentModified], and the editor asks
    again. *)

val run : input:Unix.file_descr -> output:Unix.file_descr -> unit
(** [run ~input ~output] serves one editor, which writes to [input] and reads
    from [output], until it says that the server should exit or [input] ends. It
    does not close either. *)
