(** The members and the elements of a place, as places of their own.

    Most of what a part is follows from its declaration, and two things from
    what it is in:

    {v
    void f(const Pair* p, virtio::desc_t[4]* descs) {
        p.first         a `const int`, as *p is `const`
        descs[1]        aligned to 16, as the array is and the size of one is 16
    }
    v}

    {!Ty.inside} says how the first works, and {!Layout.alignment_of_element}
    and {!Layout.alignment_of_member} how the second does. *)

val element : Ty.structs -> array:Ty.slot -> Ty.t -> Ty.slot
(** [element structs ~array ty] is the place of any one element, of type [ty],
    of an array at the place [array]. *)

val element_behind : Ty.structs -> Ty.pointer -> Ty.slot
(** [element_behind structs pointer] is the place `p[i]` for a `p` of the type
    [pointer], with any `i`. For `p[0]` it can have less alignment than `*p`. *)

val member : Ty.structs -> outer:Ty.slot -> Ty.slot -> Ty.slot
(** [member structs ~outer declared] is the place of a member that is declared
    as [declared], in a struct, a union or an enum union at the place [outer].
*)
