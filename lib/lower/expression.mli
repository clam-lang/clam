(** Turns an expression into the statements that compute it, and a value.

    {v
    int f(int a, int b, int c) {
        return a + b * c;
    }
    v}

    An expression is a tree. The operands of a node are lowered first, from left
    to right, and then the node itself is one step. Every step but the last puts
    its result in a temporary, for the step that uses it:

    {v
             +                       int %3 = b * c;
           /   \                     int %4 = a + %3;
          a     *                    return %4;
               / \
              b   c
    v}

    `a`, `b` and `c` need no statement: each is a [Load], a value that is
    already there. {!Core_build} keeps the statements in order, and copies such
    a value if something that comes later could change it.

    {1 Values and places}

    An expression is asked for in the form that is needed next, and gives no
    more statements than that takes. For `a + b`:

    {v
                    gives             statements
    --------------  ----------------  -------------------
    rvalue          the step a + b    none
    operand         what is in %1     int %1 = a + b;
    place_of_value  %1 itself         int %1 = a + b;
    effects         nothing           int %1 = a + b;
    v}

    The assignment `x = a + b;` asks for the [rvalue], so it is the one
    statement `x = a + b;` in Core, with no temporary. *)

val rvalue : State.t -> Typed.expr -> Core.rvalue Core_build.t
(** [rvalue st e] is the last step of [e], not taken yet, after the statements
    of its operands. *)

val operand : State.t -> Typed.expr -> Core.operand Core_build.t
(** [operand st e] is the value of [e], ready to be used by another step. *)

val condition : State.t -> Typed.expr -> Core.operand Core_build.t
(** [condition st e] is [e] as a `bool`: itself if it is one, and otherwise
    whether it is not zero or null. *)

val effects : State.t -> Typed.expr -> unit Core_build.t
(** [effects st e] is what [e] does, for an expression whose value is not used,
    such as `done(1);` or `i++;`. It can be of type `void`. A value is still
    computed if there is one, as that can fail a check. *)

val place : State.t -> Typed.place -> Core.place Core_build.t
(** [place st p] is the place [p], such as `xs[i]` or `p.next.count`, for an
    assignment or an `&`. Its statements find it: they follow pointers that are
    computed, and check indexes. *)

val place_of_value : State.t -> Typed.expr -> Core.place Core_build.t
(** [place_of_value st e] is where the value of [e] is. That is a place of the
    program if [e] reads one, and otherwise a temporary that it is put in, as
    for the result of a call. *)
