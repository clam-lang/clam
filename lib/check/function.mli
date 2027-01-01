(** Checks one function with a body: its parameters and its result, which must
    have a size, and then the body ({!Statement}).

    {v
    int sum(int[] xs) {
        int total = 0;
        for (size_t i = 0; i < xs.len; i++) total += xs[i];
    }

    error: missing `return` in a function that returns `int`
    v} *)

val check : State.t -> Modules.t -> Ast.fn_decl -> Typed.fn option
(** [check st module_ decl] is the function that [decl] defines, with a type on
    every expression. [module_] has the names of the top level that [decl] sees:
    those of the file, or of a module in braces or a functor in it. [st.flow] is
    left at the end of the body.

    It is [None] if [decl] has no body. It is also [None] if what declares the
    function was reported, as for one with two declarations that differ in how
    many parameters there are. *)
