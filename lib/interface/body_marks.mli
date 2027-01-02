(** What the attributes say of the bodies of structs, unions, enums and enum
    unions, as `nodiscard` of a whole body, or `deprecated` of its members.

    A body of a module type is another one in each module that is given it, and
    a body of a functor in each application:

    {v
    module type Save {
        type Error = struct {
            [[deprecated]] int code;     {!add}, for the body of Save::Error
        };
    }

    module m : Save = disk;              {!instantiate}, for that of m::Error

    module twice(elem : Any) {
        type Both = struct {
            [[deprecated]] int first;    {!add}, for the body in `twice`
        };
    }

    module t = twice(disk);              nothing: {!find} looks in `twice`
    v} *)

type 'a t

val empty : 'a t

val union : 'a t -> 'a t -> 'a t
(** [union a b] has what is in [a] or in [b]. *)

val add : Symbol.Body_id.t -> 'a -> 'a t -> 'a t
(** [add id mark t] is [t], in which the body [id] has [mark]. *)

val find : Symbol.Body_id.t -> 'a t -> 'a option
(** [find id t] is the mark of the body [id], or of the body in a functor that
    [id] is made from. It is [None] if there is none. *)

val instantiate : Symbol.Body_id.t -> of_:Symbol.Body_id.t -> 'a t -> 'a t
(** [instantiate id ~of_ t] is [t], in which [id] has the mark of [of_], if that
    has one. [id] is the body of an instance of a module type, and [of_] the one
    that it is made from. *)

val filter : (Symbol.Body_id.t -> bool) -> 'a t -> 'a t
(** [filter is_own t] has the bodies of [t] for which [is_own] is true. *)
