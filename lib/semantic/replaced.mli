(** A text in which some names were replaced by another, and where each place of
    the one text is in the other. {!Clash} compares the names of a file before
    and after a rename with it.

    {v
    before   int total = 1; int twice = total * 2;
    after    int n = 1; int twice = n * 2;

             before    after
    total    4..9      4..5      replaced by n
    twice    19..24    15..20    moved
    total    27..32    23..24    replaced by n
    v} *)

type t

val make : text:string -> spans:Source.Span.t list -> by:string -> t
(** [make ~text ~spans ~by] is [text] with [by] in the place of each of [spans],
    which are in the order of the text and do not overlap. *)

val text : t -> string
(** [text t] is the text after the replacement. *)

val is_replaced : t -> Source.Offset.t -> bool
(** [is_replaced t offset] is whether a name that was replaced starts at
    [offset] of the text before. *)

val before : t -> Source.Offset.t -> Source.Offset.t
(** [before t offset] is where [offset] of the text after is in the text before.
    An offset inside a new name is at the start of the name that it replaced. It
    costs the logarithm of the number of the names that were replaced. *)
