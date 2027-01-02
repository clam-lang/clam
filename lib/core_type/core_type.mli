(** The types of Core's values and places. Each is found from the value or the
    place alone, with no table of variables, as Core has a type wherever its
    parts do not give one.

    {1 How the type of a place is found}

    It starts with the slot of the root, and each projection leads from one slot
    to the next. For `&p.x` in this program:

    {v
    type P = struct { int x; int y; };

    const int* x_of(const P* p) {
        return &p.x;
    }
    v}

    the slots are

    {v
    place     found by                      slot
    -----     --------                      ----
    p         of_root                       const P*
    *p        of_projection Deref           const P
    p->x      of_projection (Member x)      const int
    v}

    `x` is declared as an `int`, but it is inside of something `const`, so it is
    `const` too. The address of a `const int` is a `const int*`, which is what
    {!of_rvalue} gives for the [Address_of]:

    {v const int* %1 = &p->x; v} *)

(** {1 Types and slots}

    A {!Core.slot} is what a place can hold, with the access to the place
    itself. *)

val unqualified : Core.ty -> Core.slot
(** [unqualified ty] is a place that holds a [ty], and is neither `const` nor
    `volatile`. *)

val compare : Core.ty -> Core.ty -> int
(** [compare a b] is an order for maps and sets. Two types are equal if they are
    the same one, with the same qualifiers. It compares a struct by its id, as
    [Symbol.Body_id.compare] does, and never looks at all that OCaml's generic
    [compare] would: the id of a struct of an application has the whole
    application in it. *)

val compare_slots : Core.slot -> Core.slot -> int
(** [compare_slots a b] is such an order for places: two are equal if they hold
    the same type, as [compare] says, with the same access and alignment. *)

val equal : Core.ty -> Core.ty -> bool
(** [equal a b] is whether [a] and [b] are one type with the same qualifiers, as
    for [compare]. OCaml's [=] raises for a type of an application
    ([Incomparable]). *)

val compare_imports : Core.import -> Core.import -> int
(** [compare_imports a b] is an order in which two imports are equal if they
    declare the same function or variable with the same type. *)

val equal_imports : Core.import -> Core.import -> bool
(** [equal_imports a b] is whether [compare_imports a b] is 0. *)

val compare_globals : Core.global -> Core.global -> int
(** [compare_globals a b] is an order of functions, variables and macros, which
    is 0 if {!equal_globals}. *)

val equal_globals : Core.global -> Core.global -> bool
(** [equal_globals a b] is whether [a] and [b] are one function, variable or
    macro. A variable of a C header also has to have the same type in both, and
    a function that is declared `extern` has to be `noreturn` in both or in
    neither. *)

val drop_outer_restrict : Core.ty -> Core.ty
(** [drop_outer_restrict ty] is the type of what is read from a place that holds
    a [ty]. As in C, a copy of a `restrict` pointer is not `restrict`. With the
    types as the text of Core has them:

    {v
    int* restrict              gives  int*
    int* restrict[2]           gives  int*[2]           an array of them
    int* restrict*             gives  int* restrict*    it is not the outer one
    v} *)

val signatures_compatible : Core.signature -> Core.signature -> bool
(** [signatures_compatible a b] is whether the function types [a] and [b] are
    compatible in C (C23 6.7.7.4): they are the same but for what only Core has
    in the type of a pointer or a function. That is a `restrict` on a parameter
    itself or on the result, and the alignment of what a pointer points to. A
    call of a function of type [a] through a pointer to one of type [b] is then
    defined in C, in both directions:

    {v
    a                     b                                compatible
    int(int* p)           int(int* restrict p)             true
    int(int* restrict p)  int(int* p)                      true
    int(int* p)           int(alignas(16) int* p)          true
    int(int(int* )* f)    int(int(int* restrict)* f)       true
    int(int* p)           int(const int* p)                false
    int(int[] s)          int(alignas(16) int[] s)         false: two structs in C
    v}

    A cast between pointers to functions can make each of these changes, and a
    call through the result is defined either way. *)

val qualifiers : Core.slot -> Qualifier.qualifiers
(** [qualifiers slot] is what is written after the type of [slot]: `const` and
    `restrict` for `int* const restrict p`. Only the `const` is in the access of
    the slot, as the `restrict` is in the type of the pointer. *)

val is_subtype : Core.ty -> Core.ty -> bool
(** [is_subtype sub super] is whether a value of type [sub] can be used as a
    [super] with no conversion, also in C: a pointer with a `restrict` itself,
    or to what is more aligned, as one without, and a pointer to a function by
    {!is_subsignature}. Any other type is a subtype of only itself. *)

val is_subsignature : Core.signature -> Core.signature -> bool
(** [is_subsignature sub super] is whether a function of type [sub] can be used
    as one of type [super], which is so in Clam ([Ty.is_subtype]) where a
    function of a module stands for the member of its module type. This is a
    second reading of the same rule, so that {!Core_check} does not trust the
    checker. Core has one type for `T*` and `T*?`, so a null is not seen here:

    {v
    sub                        super                    is_subsignature
    int(int*, int)             int(int* restrict, int)  true
    int(int* restrict)         int(int* )               false
    int(int* )                 int(alignas(16) int* )   true
    int(alignas(16) int* )     int(int* )               false
    int(int(int* restrict)* )  int(int(int* )* )        true: twice around
    int(int** )                int(int* restrict* )     false: behind a pointer
    v} *)

val imported : Core.import -> Core.global
(** [imported import] is the function or the variable that [import] declares. *)

val pointer_to : Core.slot -> Core.ty
(** [pointer_to slot] is the type of the address of such a place: `const int*`
    for a `const int`. *)

val slice_of : Core.slot -> Core.ty
(** [slice_of element] is the type of a slice of such elements: `const int[]`
    for a `const int`. *)

(** {1 What is behind or inside a type}

    Those that take a type raise for one of another kind. [Core_check], where it
    is run, finds such a mistake first and says where it is. *)

val pointee : Core.ty -> Core.slot
(** [pointee ty] is the place that a pointer of type [ty] leads to, as it is
    seen through the pointer: a `const int` for a `const int*`. It raises if
    [ty] is not a [Pointer], and so for a [Function_pointer]. *)

val array_element : Core.ty -> Core.ty
(** [array_element ty] is what an array of type [ty] has in it: `int` for
    `int[2]`. It raises if [ty] is not an array. *)

val slice_element : Core.ty -> Core.slot
(** [slice_element ty] is the place of an element of a slice of type [ty]: a
    `const int` for `const int[]`. It raises if [ty] is not a slice. *)

val slice_members : Core.slot -> Core.member_decl iarray
(** [slice_members element] is the two members of a slice of such elements: the
    pointer `ptr` and the `size_t` `len`. So a slice can be handled as a struct,
    although it has no declaration. *)

val signature : Core.ty -> Core.signature
(** [signature ty] is that of the functions that a pointer of type [ty] can
    point to. It raises if [ty] is not a [Function_pointer]. *)

(** {1 Places} *)

val of_root : Core.root -> Core.slot
(** [of_root root] is the slot of the variable [root]. *)

val is_through_pointer : Core.projection -> bool
(** [is_through_pointer projection] is whether [projection] leads out of what
    the outer place is in. It is true for `*p` and `p[i]`, and false for `s.x`,
    `#tag(s)` and an element of an array, which are parts of the outer place. *)

val is_bit_field : Core.projection list -> bool
(** [is_bit_field projections] is whether a place with these [projections] is a
    bit-field, as `flags.level` after [struct flags { int level : 4; };]. Only
    the last one counts. *)

val of_projection : Core.slot -> Core.projection -> Core.slot
(** [of_projection outer projection] is the place that [projection] leads to
    from a place [outer]. As in C, a part of what is `const` or `volatile` is so
    too. What a pointer leads to has only the access that is in the type of the
    pointer.

    The alignment is one that the place has for certain, and it can have more:
    to know that an element has the alignment of its array takes its size. So an
    [Address_of] has the alignment itself.

    It raises if [outer] is not what [projection] starts from, as for a [Deref]
    of an `int`. It does not check that a [Member] is one of [outer]. *)

val of_place : Core.place -> Core.slot
(** [of_place place] is the slot at the end of all the projections of [place].
*)

(** {1 Values} *)

val of_aggregate : _ Core.aggregate -> Core.ty
(** [of_aggregate aggregate] is the type of what [aggregate] makes: for
    [(int[2]){n, 1}] it is [int[2]], with a length for each value. *)

val of_static : Core.static -> Core.ty
(** [of_static static] is the type of a value that a module's variable starts
    as. *)

val of_operand : Core.operand -> Core.ty
(** [of_operand operand] is the type of a value that is already there. What is
    loaded from a place has the type there, without a `restrict` of its own. *)

val of_rvalue : Core.rvalue -> Core.ty
(** [of_rvalue rvalue] is the type of what the step gives, and so that of a
    temporary for it. A [Check_bound] gives a `size_t`, and a [Compare] a
    `bool`. *)

val declaration_of : Core.adt -> Core.declaration
(** [declaration_of adt] is [adt] without its members. *)

val slots_of : Core.body -> Core.slot list
(** [slots_of body] is the type of each member of a struct or a union, or of
    each payload of an enum union. A bit-field that is only padding is no
    member. *)

val is_assignable : Core.adt Symbol.Body_id.Map.t -> Core.slot -> bool
(** [is_assignable adts slot] is whether nothing in [slot] is `const`, neither
    the place itself nor a member of a struct in it, at any depth. A pointer to
    something `const` does not count. [is_assignable adts] goes through each
    struct once, however many slots it is asked about: apply it to [adts] once
    and keep the function.

    {v
    type Named = struct { const int id; int uses; };

    Named          no: the member id is const
    Named[2]       no: its elements are not assignable
    Named*         yes
    const int*     yes
    int* const     no
    v}

    [adts] are the structs of the module. One that is not in it counts as
    assignable. *)
