(** Which types are `nodiscard`, so that a call that returns one is warned of if
    nothing uses the result.

    {v
    [[nodiscard]] type Error = struct {
        int code;
    };

    Error save(int n);

    save(1);              warning: unused `Error` that must be used
    v}

    The mark is not in the {!Ty.t}, as no two types differ by it. It is kept by
    what makes a type its own: the body of a struct, a union, an enum or an enum
    union, and the symbol of an abstract type. Other names for the type, as
    `type Failure = Error;`, have the same, and need nothing here.

    A module type has types of its own, and each module that is given it has
    others, made from those. So a mark is copied as they are made:

    {v
    module type Save {
        [[nodiscard]] type Error;       Save::Error    add
        Error save();
    }

    module m : Save = disk;             m::Error       copied from Save::Error
    v}

    What a functor makes is found by the type in the body of the functor. *)

type t

val empty : t

val union : t -> t -> t
(** [union a b] has what is in [a] or in [b]. *)

val add : Ty.t -> Attributes.mark -> t -> t
(** [add ty mark t] is [t], in which [ty] is `nodiscard`. It raises if [ty] is
    not a struct, a union, an enum, an enum union or an abstract type, as
    [Attributes.check] reports the attribute on any other. *)

val find : Ty.t -> t -> Attributes.mark option
(** [find ty t] is what the attribute of [ty] says, or [None] if [ty] is not
    `nodiscard`. *)

val instantiate : Symbol.Body_id.t -> of_:Symbol.Body_id.t -> t -> t
(** [instantiate id ~of_ t] is [t], in which [id] is `nodiscard` if [of_] is.
    [id] is the body of an instance of a module type, and [of_] the one that it
    is made from. *)

val filter :
  is_own_body:(Symbol.Body_id.t -> bool) -> is_own:(Symbol.t -> bool) -> t -> t
(** [filter ~is_own_body ~is_own t] has the bodies and the abstract types of [t]
    for which these are true. *)
