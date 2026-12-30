(** What a declaration in a header is, where it is, and what it uses. *)

val place_of : 'unit Clang.cursor -> C_include.place option
(** [place_of cursor] is where [cursor] is written, or [None] if that is in no
    file, as for what clang declares by itself. *)

val is_internal : 'unit Clang.cursor -> bool
(** [is_internal cursor] is whether each C file has its own, as of a `static`
    function. *)

val members_of : 'unit Clang.cursor -> 'unit Clang.cursor list
(** [members_of cursor] is the members of a struct or a union with a name, and
    the anonymous ones. *)

val is_function_or_variable : 'unit Clang.cursor -> bool

val enumerators_of : 'unit Clang.cursor -> 'unit Clang.cursor list
(** [enumerators_of cursor] is the enumerators of an enum. *)

val references : 'unit Clang.cursor -> 'unit Clang.cursor list
(** [references cursor] is the declaration of each name in an expression, a body
    or a type. For `(tick(), LIMIT)` with an enumerator `LIMIT`, that is the
    function `tick` and the enumerator. One that is named twice is there twice.
*)
