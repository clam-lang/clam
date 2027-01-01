(** Lines of C that come after some headers, to ask clang about their macros.

    Each probe is a function on a line of its own. This one asks what `LIMIT`
    expands to:

    {v
    #define LIMIT (3 + 4)
    void clam_text_0(void) { __auto_type text = CLAM_TEXT_OF(LIMIT); }
    v}

    [text] is ["(3 + 4)"] there. A probe with an error in it is an answer too:
    the macro cannot be used in that way. *)

(** {1 What a name is} *)

val value_name : int -> string
(** [value_name i] is the name of the {!value_probe} with number [i]. *)

val value_probe : int -> string -> string
(** [value_probe i name] asks for the type and the value of [name], and whether
    it is an expression at all:

    {v
    __attribute__((unavailable)) void clam_value_0(void)
    { __auto_type clam_value = (LIMIT); }
    v}

    It is on one line. In a function that is `unavailable` itself, a use of such
    a name is no error. So the probe of `#define LIMIT old_limit` is valid, and
    what is in it says which name the header forbids. *)

(** {1 What a macro expands to} *)

val text_macros : string
(** The definition of `CLAM_TEXT_OF`, which has to come before the probes that
    {!expansion_probe} writes. *)

val type_probe : int -> string -> string
(** [type_probe i text] is the same for a type, which C writes as [text]. The
    variable is a pointer to it:

    {v void clam_value_2(void) { __auto_type clam_value = ((struct s* )0); } v}
*)

val expansion_name : int -> string
(** [expansion_name i] is the name of the {!expansion_probe} of the macro with
    number [i]: `clam_text_0` above. *)

val expansion_probe : string -> string -> string
(** [expansion_probe probe name] is the line above, for a function [probe] and
    the macro [name]. *)

val expansion : string -> 'unit Clang.cursor String.Map.t -> string option
(** [expansion probe valid] is what the macro of an {!expansion_probe} expands
    to: `(3 + 4)` above. It is [None] if [probe] is not in [valid], which is
    from {!valid_functions}. *)

(** {1 Reading a probe} *)

val valid_functions :
  path:Path.t -> 'unit Clang.unit_ -> 'unit Clang.cursor String.Map.t
(** [valid_functions ~path unit_] is the functions of the file at [path] with no
    error on their line, by name. *)

val variable_inside : 'unit Clang.cursor -> 'unit Clang.cursor option
(** [variable_inside cursor] is the first variable that is declared in a
    function. *)

val string_inside : 'unit Clang.cursor -> 'unit Clang.cursor option
(** [string_inside cursor] is the string literal that an expression is, with
    nothing around it but brackets and conversions. *)

val units_written : string -> int list
(** [units_written text] is the bytes of a string literal as clang writes it,
    with its quotes. *)
