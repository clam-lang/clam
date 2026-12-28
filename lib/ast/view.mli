(** A node of the tree, with what kind it is in its type.

    An [[ `If_stmt ] t] and a [[ `While_stmt ] t] are both a [Cst.Node.t]. But
    they are different types, so one is not taken for the other. The name of the
    kind is only in the type and not in the value, and costs nothing. *)

type +'k t = private Cst.Node.t
(** A node of the kind ['k]. As it is [private], it can be used as a node with a
    coercion, but a node cannot be used as a view without [unsafe]. *)

val unsafe : Cst.Node.t -> 'k t
(** [unsafe node] is [node] as a view of any kind that the caller asks for.
    Nothing is checked. Use the casts in [Cast], which look at the kind. *)
