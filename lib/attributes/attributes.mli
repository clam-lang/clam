(** What the attributes of C23 say about a declaration, as `[[nodiscard]]`, and
    whether each is where it can be.

    {v
    [[nodiscrad]] int a = 1;                    cannot find attribute
                                                `nodiscrad`
    [[noreturn]] int b = 2;                     misplaced `noreturn` attribute
    v}

    {!check} goes through a whole file once and reports what is wrong with any
    attribute in it. So the phases that ask what an attribute says report
    nothing themselves, and none is left out because no phase looks at the place
    where it is.

    An attribute can be written with `__` around its name, as in C23:
    `[[__nodiscard__]]`. `[[_Noreturn]]` is `[[noreturn]]`. *)

(** What a statement of attributes alone, as `[[fallthrough]];`, says in a
    function. *)
type statement =
  | Fallthrough of Source.Span.t  (** and where the attribute is *)
  | Nothing  (** as `[[]];`, or something that {!check} reports *)

val statement : Ast.attr_decl -> statement
(** [statement decl] is what [decl] says. Whether the next case of a `switch`
    follows it is for the caller to find out. *)

val is_noreturn : Ast.attr_spec list -> bool
(** [is_noreturn specs] is whether [specs], the attributes of a function, have
    `noreturn`. *)

type mark = { text : string option }
(** What `deprecated` or `nodiscard` says: the text in its parentheses, which is
    [None] if there are none. *)

val nodiscard : Ast.attr_spec list -> mark option
(** [nodiscard specs] is what the `nodiscard` in [specs] says, and [None] if
    there is none. The [specs] are the attributes of a function or of a type. *)

val is_own_type : Ast.type_ -> bool
(** [is_own_type ty] is whether [ty] makes a type of its own, which can be
    `nodiscard`: a struct, a union, an enum or an enum union with its body, and
    not `int` or a pointer to a struct. *)

val check : Ast.file -> Source.Diagnostic.t list
(** [check file] is what is wrong with the attributes in [file]: a name that C23
    does not have, a place where one means nothing, wrong arguments, and a
    warning for one that is written twice. It takes one walk through the tree of
    [file]. *)

val misplaced_fallthrough : Source.Span.t -> Source.Diagnostic.t
(** [misplaced_fallthrough span] is the error for a `[[fallthrough]];` at [span]
    that the next case of a `switch` does not follow. *)
