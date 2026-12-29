(** What a declaration in a header is, where it is, and what it uses. *)

val place_of : Clang.cursor -> C_include.place option
(** [place_of cursor] is where [cursor] is written, or [None] if that is in no
    file, as for what clang declares by itself. *)

val is_internal : Clang.cursor -> bool
(** [is_internal cursor] is whether each C file has its own, as of a `static`
    function. *)

val static_place : Clang.cursor -> C_include.place option
(** [static_place cursor] is {!place_of} for what {!is_internal}, and [None] for
    anything else. *)

val is_function_or_variable : Clang.cursor -> bool

val references : Clang.cursor -> Clang.cursor list
(** [references cursor] is the declaration of each name in an expression, a body
    or a type. For `(tick(), LIMIT)` with an enumerator `LIMIT`, that is the
    function `tick` and the enumerator. One that is named twice is there twice.
*)
