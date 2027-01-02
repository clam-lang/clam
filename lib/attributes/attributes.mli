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

val check : Ast.file -> Source.Diagnostic.t list
(** [check file] is what is wrong with the attributes in [file]: a name that C23
    does not have, a place where one means nothing, wrong arguments, and a
    warning for one that is written twice. It takes one walk through the tree of
    [file]. *)

val misplaced_fallthrough : Source.Span.t -> Source.Diagnostic.t
(** [misplaced_fallthrough span] is the error for a `[[fallthrough]];` at [span]
    that the next case of a `switch` does not follow. *)
