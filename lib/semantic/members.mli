(** Finds the members of structs, unions and enum unions in the syntax: the
    member that a declaration declares, and the declaration of a member.

    {v
    type Point = struct {     the body starts at `struct`
        int x;                the member 0, `x`
        int y;                the member 1, `y`
    };
    v}

    The check says which member each `x` of `p.x` stands for, by the body and
    the index. These go the other way, between that and the name in the body. *)

type bodies
(** The bodies of structs, unions and enum unions that a file writes, by where
    each starts. *)

val bodies_of : Driver.analysis -> bodies
(** [bodies_of analysis] is those of the root of [analysis], with the ones in
    its functions. *)

type declared = { body_id : Ty.Body_id.t; index : int; name : string }
(** A member, by the body that has it, its index among {!Ty.all_members}, and
    its name. *)

val declared_by : Driver.analysis -> bodies -> Cst.Node.token -> declared option
(** [declared_by analysis bodies name] is the member that [name] declares in the
    root of [analysis], as the `x` of [struct { int x; }]. It is [None] if
    [name] is no name of a member. *)

val name_in_body : Cst.Node.token -> string -> Token.t option
(** [name_in_body first name] is the name [name] in the body of the struct,
    union or enum union whose first token is [first], as `struct`. It is [None]
    if that body has no member of the name, or [first] starts no body. *)
