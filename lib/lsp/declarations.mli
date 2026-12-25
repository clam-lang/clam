val in_file : Driver.file -> (Symbol.t * Token.t) list
(** Each name that a file declares at its top level, in order. A function that
    is declared and then defined is there twice. *)
