(** Which members of structs and unions, and which cases of enum unions, are
    `deprecated`.

    {v
    type Point = struct {
        int x;
        [[deprecated("use `x`")]] int left;     Point has [None] for `x`, and the
    };                                          text for `left`
    v}

    The body of an instance of a module type has those of the body that it is
    made from, and so has the body that an application of a functor makes
    ({!Body_marks}). A body with no such member is not in the table. *)

type t

val empty : t

val union : t -> t -> t
(** [union a b] has what is in [a] or in [b]. *)

val add : Symbol.Body_id.t -> Attributes.mark option list -> t -> t
(** [add id marks t] is [t] with the [marks] of the members of the body [id],
    one for each member, in order. *)

val find : Named.member -> t -> Attributes.mark option
(** [find member t] is what the attribute of [member] says, or [None] if it is
    not `deprecated`. *)

val instantiate : Symbol.Body_id.t -> of_:Symbol.Body_id.t -> t -> t
(** [instantiate id ~of_ t] is [t], in which the members of [id] are as those of
    [of_]. [of_] has been added. *)

val filter : (Symbol.Body_id.t -> bool) -> t -> t
(** [filter is_own t] has the bodies of [t] for which [is_own] is true. *)
