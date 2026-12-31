(** The language server: what an editor starts to show the errors of Clam files
    and to go from a name to its definition.

    The editor and the server send messages to each other, as the Language
    Server Protocol (LSP) has them. This is a session:

    {v
    editor                                server
    ------------------------------------  ----------------------------------
    initialize                       -->
                                     <--  what the server can do
    didOpen main.clm, with its text  -->  checks main.clm
                                     <--  its diagnostics
    didChange main.clm, a new text   -->  checks each open file again
                                     <--  the diagnostics of each
    hover, at a line and a column    -->  Hover.at
                                     <--  int sum(...)
    definition, at a place           -->  Definition.at
                                     <--  shape.clm, line 1
    exit                             -->
    v}

    A change in one open file can break any other that includes it, so all of
    them are checked. The same happens when a [.clm], a [.clmi] or a [.h]
    changes on disk, if the editor can say so. *)

val run : input:Unix.file_descr -> output:Unix.file_descr -> unit
(** [run ~input ~output] serves one editor, which writes to [input] and reads
    from [output], until it says that the server should exit or [input] ends. It
    does not close either. *)
