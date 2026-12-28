(** The directives of C's preprocessor. Clam has no preprocessor, so each is an
    error that names what replaces it:

    {v
    error: preprocessor directive `#define` is not supported
    help: use `constexpr` for a constant, and a function or a
          generic function to share code
    v}

    This is the one place the parser looks at a macro's name. Any other `#name`
    is a macro invocation, whatever the name is. *)

val at_removed : Machinery.state -> bool
(** [at_removed st] is whether the current token is [#define], [#undef], [#if],
    [#ifdef], [#ifndef], [#elif], [#elifdef], [#elifndef], [#else], [#endif],
    [#pragma], or [#line] followed by a number. `#line` alone is a macro. *)

val skip_directive : Machinery.state -> Machinery.mark -> unit
(** [skip_directive st m] reports the directive at the current token, where a
    declaration, a statement or a member starts, and skips the rest of its line.
    What it skips is an error tree in place of the node open at [m], which it
    closes. *)

val skip_directive_in_expression : Machinery.state -> Machinery.mark
(** [skip_directive_in_expression st] is as [skip_directive], for a directive
    where an expression is expected. It stops before a [;] on the line. The
    result is the mark of the error tree. *)
