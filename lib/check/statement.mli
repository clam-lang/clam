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

type function_ = {
  name : string;
  result : Ty.t;  (** what its `return`s give *)
  returns : Interface.returns;
      (** whether it can return at all. `[[noreturn]] void stop()` cannot, so
          each `return` in it is an error. *)
}
(** What a body has to know of its function. *)

val body : State.t -> function_ -> Ast.block -> Typed.stmt list
(** [body st function_ block] checks [block], the body of [function_]. Its
    parameters must have been given to [State.bind], and [st.flow] must be at
    the start of the function.

    [st.flow] is left at the end of [block]. If control can get there, a
    function that returns something is missing a `return`, and one that is
    `noreturn` returns. The caller reports both. *)
