(** What the declarations of one function in Clam must say the same, and what a
    declaration of a function says that has no effect. [Interface] uses it for
    each function that a file declares, in a `.clm`, in a `.clmi` and in a
    module type.

    Declarations agree on all that a caller can see, and only the definition
    says what only the body sees:

    {v
    int scale(int* restrict out, int n);

    int scale(int* restrict out, const int n) {    fine: `const int n` is about the body only
        *out = 2 * n;
        return n;
    }

    int scale(int* out, int n);                    error: `restrict` differs
    int scale(int* restrict dst, int n);           error: the name differs
    v}

    The second declaration can be the one of the `.clm` and the first that of
    its `.clmi`, which is what a caller sees. The types are compared before, by
    [Ty.signatures_agree]. What a C header declares keeps C's rules, which
    compare only the types ([Declared_in_c]).

    In a declaration without a body, a `const` or `volatile` on a parameter
    itself has no effect, and neither has a qualifier on the result itself
    anywhere. Each is a warning, as code that is legitimate but pointless is. *)

open Interface_intf.Types

(** {1 Declarations agree} *)

(** Where the first declaration of a function is, as far as a later one that
    differs can show it. *)
type first =
  | In_this_file of Source.Span.t option list
      (** with a span for each parameter, as {!param_span} gives it *)
  | In_the_interface
      (** the `.clmi` of the module, which is another file than the `.clm` that
          declares the function again *)

val param_span : Ast.param -> Source.Span.t option
(** [param_span p] is where a difference in the parameter [p] is shown: its
    name, or the whole parameter if it has none. *)

val disagreements :
  string ->
  Source.Span.t ->
  earlier:function_ ->
  first:first ->
  later:function_ ->
  params_at:Source.Span.t option list ->
  Source.Diagnostic.t list
(** [disagreements name span ~earlier ~first ~later ~params_at] is an error for
    each thing that a later declaration [later] of the function [name], at
    [span], says otherwise than its first declaration [earlier], which is at
    [first]. [params_at] has a span for each parameter of [later], as
    {!param_span} gives it, and [span] stands for one that has none. The types
    of the two must agree, so that they have as many parameters.

    Both must be `constexpr` or neither:

    {v
    int first(int n);
    constexpr int first(int n) {      error: `constexpr` declaration of `first` follows a non-`constexpr` declaration
        return n;
    }
    v}

    Each parameter has the same name in both, or none in both, and is `restrict`
    in both or in neither:

    {v
    int scale(int* restrict out, int n);
    int scale(int* out, int n);             error: `scale` redeclared with a different `restrict` on a parameter
    int scale(int* restrict dst, int n);    error: `scale` redeclared with a different name for a parameter
    v}

    Nothing is compared if either is declared by a C header. *)

(** {1 What has no effect} *)

val param_without_effect : Ast.type_ -> Source.Diagnostic.t list
(** [param_without_effect written] is a warning for each `const` and `volatile`
    on the parameter itself, whose type is [written], in a declaration without a
    body. Only the body can see them:

    {v
    int count(const int n);      warning: `const` on a parameter has no effect in a declaration without a body
    int count(const int n) {     fine: the body cannot assign to `n`
        return n;
    }
    v}

    A qualifier of the elements of an array counts as one of the array, as it
    does for a variable: it is in `const int[4] a`. One that is about what a
    pointer points to, as in `const int* p`, is not about the parameter. A
    `restrict` is, but a caller sees it, so it is no warning. *)

val result_without_effect : Ast.type_ -> Source.Diagnostic.t list
(** [result_without_effect written] is a warning for each `const`, `volatile`
    and `restrict` on the result itself, whose type is [written]. The caller
    gets a value, which is in no place:

    {v
    const int twice(int n);             warning: `const` on the result of a function has no effect
    int* restrict first(int* p);        warning: `restrict` on the result of a function has no effect
    const int* name(int n);             fine: about what the pointer points to
    v} *)
