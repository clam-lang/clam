(** The string literals of a module that are too long to be one in C.

    A C compiler only has to accept a string literal of up to 4095 characters,
    and with `-pedantic-errors` clang and GCC accept no longer one. A longer
    text is an array of numbers instead, which has no such limit. With 5000
    times the letter `y` in [c"..."], the C has

    {v
    static const char clam_text_1[] = {121, 121, ..., 0};
    (puts)(((const void* )((const char* )clam_text_1)));
    v}

    (shortened). Clang then does not see that it is a text, so it has no
    warnings about a format that is so long. *)

type t
(** The long texts of a module, each with a number. *)

type text = { element : Integer.t; units : int iarray }
(** The parts of a [Core.Text]. *)

val empty : t

val in_core : Core.t -> t
(** [in_core core] is the long texts in the variables and the functions of
    [core], each once. *)

val name : text -> t -> string option
(** [name text long_texts] is the name of the array for [text], as
    `clam_text_1`. It is [None] for a text that is short enough. *)

val bindings : t -> (string * text) list
(** [bindings long_texts] is the name of each array and its text, the first one
    first. *)
