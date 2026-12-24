(** The directives of C's preprocessor, which are errors that name what replaces
    them. This is the one place the parser looks at a macro's name. *)

val at_removed : Machinery.state -> bool
(** At [#define], [#undef], [#if], [#ifdef], [#ifndef], [#elif], [#elifdef],
    [#elifndef], [#else], [#endif], [#pragma], or [#line] followed by a number.
*)

val line : Machinery.state -> Machinery.mark -> unit
(** Report the directive and skip the rest of its line, as an error tree at the
    mark: a directive where a declaration, a statement or a member starts. *)

val in_expression : Machinery.state -> Machinery.mark
(** Report the directive and skip the rest of its line up to a [;]: a directive
    where an expression is expected. *)
