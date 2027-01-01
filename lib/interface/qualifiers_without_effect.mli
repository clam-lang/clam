(** The qualifiers of a parameter or of a result of a function that have no
    effect where they are written. Each is a warning, as code that is legitimate
    but pointless is. [Interface] asks for the declarations of functions, and
    [Elaborate] for function types:

    {v
    int count(const int n);          warning: no body can see the `const`
    int count(const int n) {         fine: the body cannot assign to `n`
        return n;
    }

    const int twice(int n);          warning: the result is a value
    void(const int)* callback;       warning: a function type has no body
    v} *)

(** Where the parameter is written, which has no body that could see what is
    about the parameter itself. *)
type param_of =
  | Declaration_without_body  (** `int count(const int n);` *)
  | Function_type  (** `void(const int)*` *)

val param : param_of -> Ast.ty -> Source.Diagnostic.t list
(** [param param_of written] is a warning for each `const` and `volatile` on the
    parameter itself, whose type is [written], in the place [param_of]:

    {v
    int count(const int n);       warning: `const` on a parameter has no effect in a declaration without a body
    void(const int)* callback;    warning: `const` on a parameter of a function type has no effect
    v}

    A qualifier of the elements of an array counts as one of the array, as it
    does for a variable: it is in `const int[4] a`. One that is about what a
    pointer points to, as in `const int* p`, is not about the parameter. A
    `restrict` is, but it is no warning: a caller sees it in a declaration, and
    what it means in a function type is not decided. *)

val result : Ast.ty -> Source.Diagnostic.t list
(** [result written] is a warning for each `const`, `volatile` and `restrict` on
    the result itself, whose type is [written], in a declaration or in a
    function type. The caller gets a value, which is in no place:

    {v
    const int twice(int n);             warning: `const` on the result of a function has no effect
    int* restrict first(int* p);        warning: `restrict` on the result of a function has no effect
    const int(int)* f;                  warning: `const` on the result of a function has no effect
    const int* name(int n);             fine: about what the pointer points to
    v} *)
