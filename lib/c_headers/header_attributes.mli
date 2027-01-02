(** Finds the attributes in a declaration of C as clang writes it
    ([Clang.head]). Libclang does not give what most of them say. *)

val in_head : string -> string list
(** [in_head head] is each attribute of the declaration [head] in order, without
    the brackets before it and with what comes after it. For

    {v __attribute__((cold)) int f(int *a [[gnu::nonnull]]) v}

    it is `cold)) int f(int *a ` and `gnu::nonnull]])`. The attributes of the
    parameters are there too. *)

val is_noreturn : string -> bool
(** [is_noreturn head] is whether the declaration [head] is one of a function
    that does not return: `[[noreturn]] void f()`, `[[_Noreturn]] void f()` or
    `_Noreturn void f()`. Clang writes that keyword before everything else.

    `__attribute__((noreturn))` is not seen. Clang makes it a part of the type
    of the function ([Clang.function_attribute]). *)

val text : string -> after:string -> before:string -> string option
(** [text attribute ~after ~before] is the text in [attribute], one of
    {!in_head}, between [after], with which it starts, and the last [before] in
    it, as clang does not escape what the text has. For

    {v warning("say "no""))) int f(int n) v}

    [after] is [{|warning("|}] and [before] is [{|")))|}]. It is [None] if
    [attribute] is another one. *)

val nodiscard : 'unit Clang.cursor -> Attributes.mark option
(** [nodiscard cursor] is what `[[nodiscard("text")]]` says at the declaration
    [cursor], of a function, a struct, a union or an enum. It has no text for
    `__attribute__((warn_unused_result))`, which means the same. It is [None] if
    [cursor] has neither. *)
