(** All the statements of a function of Core, for what does not ask where each
    one is. *)

val all : Core.stmt list -> Core.stmt list
(** [all stmts] is [stmts] and every statement that is inside one of them, in
    the order of the program. One that has others in it comes before them, and
    still has them:

    {v
    if (x) {
      f();
      g();
    }
    return;

    all: the `if`, `f();`, `g();`, `return;`
    v}

    The time is linear in the number of statements, however deep they are. *)
