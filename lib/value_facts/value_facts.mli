(** What is true of a value because it is true of everything in it, however
    deep: that it can be assigned, that it takes no room, and that it has a
    zero.

    {v
    type Id = struct { const int number; };
    type Item = struct { Id id; int count; };
    type Shelf = struct { Item[100] items; };

    void move(Shelf* from, Shelf* to) {
        *to = *from;          error: cannot assign to a `const` value
    }
    v}

    Whether a `Shelf` can be assigned depends on `Item`, and that on `Id`:

    {v
    Shelf    no     its `items` are of `Item`
    Item     no     its `id` is an `Id`
    Id       no     `number` is `const`
    v}

    The answer for each struct is kept. The next assignment of a `Shelf` looks
    at nothing but that, and one of an `Item` does too. Without this, a struct
    that is nested 4000 deep would be gone through at each place that uses it.

    So each function here is applied in two steps. Apply it to what gives the
    bodies once, and use the result for many types. A body is asked for once,
    and has to be final then. [body_of] gives [None] for a struct that a C
    header only declares. *)

type body_of := Ty.Body_id.t -> Ty.body option

val is_assignable : body_of -> Ty.slot -> bool
(** [is_assignable body_of slot] is whether nothing in [slot] is `const`:
    neither the place, nor a member however deep in it.

    {v
    type Item = struct { const int id; int count; };

    void f(Item a, Item b) {
        a = b;
    }
    v}

    Here it is false for `a`, whose own access is [Mutable], as the assignment
    would change `a.id`:

    {v error: cannot assign to a `const` value v}

    What is behind a pointer is not in the place, so a `const int* p` can be
    assigned to. It raises for a struct without a body. *)

val has_size_zero : body_of -> Ty.t -> bool
(** [has_size_zero body_of ty] is whether a value of [ty] takes no room:

    {v
    struct {}                              yes
    struct { struct {} a; struct {} b; }   yes
    union { struct {} a; }                 yes
    struct {}[4]                           yes
    struct { unsigned int : 0; }           yes, the bit-field has no bits
    struct { struct {} a; int b; }         no
    enum union { void a; }                 no, it has a tag
    v}

    It is [false] for an abstract type and for a struct without a body, whose
    sizes are not known. *)

val has_zero :
  body_of -> enumerators:(Ty.Body_id.t -> Ty.enumerator list) -> Ty.t -> bool
(** [has_zero body_of ~enumerators ty] is whether every part of a [ty] can be
    zero, `false` or null, so that empty braces can stand for one. [enumerators]
    gives those of an enum.

    {v
    int, bool, double             yes
    int*?                         yes, null
    int*                          no, it is never null
    int[]                         no, it has a pointer to the first element
    int[2]                        as its element
    enum { A, B }                 yes, A is 0
    enum { ONE = 1, TWO }         no
    struct, union                 if every member has one
    enum union                    no
    v}

    It raises for a struct without a body. *)
