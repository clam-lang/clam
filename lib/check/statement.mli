(** Checks the statements of a function, and the declarations among them.

    {!Expression} finds the types. What is done here is about the order in which
    things happen: which variables are declared, which paths control takes, what
    a `break` leaves, and what is deferred when it does.

    {v
    int find(int[] xs, int wanted) {
        size_t i = 0;
        rows: while (i < xs.len) {    While, with a new label
            if (xs[i] == wanted) {
                break rows;           Break 0
            }
            i += 1;                   Assign, with the operator Add
        }
        return (int)(i);
    }
    v}

    In the result a jump names its loop by a [Typed.label], also where the
    program leaves the name out. *)

val body : State.t -> result:Ty.t -> Ast.block -> Typed.stmt list
(** [body st ~result block] checks [block], the body of a function that returns
    [result]. Its parameters must have been given to [State.bind], and [st.flow]
    must be at the start of the function.

    [st.flow] is left at the end of [block]. If control can get there, a
    function that returns something is missing a `return`, which the caller
    reports. *)
