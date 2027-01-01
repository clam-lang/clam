(** What the declarations of one function in Clam must say the same. [Interface]
    uses it for each function that a file declares, in a `.clm`, in a `.clmi`
    and in a module type, and [Matching] for a module against its module type.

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

    What a declaration says that has no effect, as the `const` of a parameter
    without a body, is in {!Qualifiers_without_effect}. *)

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

(** {1 A module against its module type} *)

(** How a parameter of a later declaration differs from the same parameter of
    the first, when the types agree. *)
type param_difference =
  | Restrict_differs of { earlier : Ty.aliasing }
      (** `int* out` for `int* restrict out`, or the other way round *)
  | Name_differs of { earlier : string option; later : string option }
      (** `int count` for `int n`, or a parameter with a name for one without *)

type numbered_difference = { position : int; difference : param_difference }
(** The first parameter that differs, counted from 1. *)

val first_param_difference :
  earlier:function_ -> later:function_ -> numbered_difference option
(** [first_param_difference ~earlier ~later] is the first parameter in which
    [later] says otherwise than [earlier], by the rules of {!disagreements}.
    [Matching] uses it for a function of a module against the member of its
    module type, which is [earlier], as a `.clmi` is the first declaration of
    its `.clm`:

    {v
    module type Getter {
        int get(int* restrict out, int n);
    }

    module counter {
        int get(int* restrict out, int count) {
            return *out + count;
        }
    }

    module viewed : Getter = counter;       error: parameter 2 is `n` in the module type, and `count` in the module
    v}

    It is [None] if the two have a different number of parameters, whose types
    are reported, or if either is declared by a C header. *)
