(** A part of a source text: the tokens, the nodes of the tree and the
    diagnostics all say with one where they are.

    [start] is the offset of the first byte, from 0, and [stop] is the offset
    after the last one. In `int x = 1;` the span of `x` is [4..5] and that of
    the whole declaration is [0..10]:

    {v
    i n t   x   =   1 ;
    0 1 2 3 4 5 6 7 8 9 10
            |-|               4..5
    v}

    A span with [start = stop] covers nothing and is a place between two bytes,
    such as the end of the file. *)

type t = { start : Offset.t; stop : Offset.t }

val make : Offset.t -> Offset.t -> t
(** [make start stop] is the span from [start] up to [stop], which is not
    included. *)

val equal : t -> t -> bool

val compare : t -> t -> int
(** [compare a b] orders spans by their start, and then by their stop. *)

module Set : Set.S with type elt = t
module Map : Map.S with type key = t

val contains : t -> Offset.t -> bool
(** [contains span offset] is whether the byte at [offset] is in [span]. The
    span of `x` above, [4..5], contains 4 and not 5. An empty span contains
    nothing. *)

val text : string -> t -> string
(** [text source span] is the part of [source] that [span] covers. It raises
    [Invalid_argument] if [source] ends before the span does. *)

val pp : Format.formatter -> t -> unit
(** Prints the span as [4..5]. *)
