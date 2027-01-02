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

    int scale(int* restrict dst, int n);           error: the name differs
    v}

    The second declaration can be the one of the `.clm` and the first that of
    its `.clmi`, which is what a caller sees. The types are compared before, and
    a `restrict` on a parameter itself is a part of them: by
    [Ty.signatures_agree] in one file, and by [Ty.is_subtype] for a function
    against the `.clmi` or the member of a module type. What a C header declares
    keeps C's rules, which compare only the types ([Declared_in_c]).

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

    Each parameter has the same name in both, or none in both:

    {v
    int scale(int* restrict out, int n);
    int scale(int* restrict dst, int n);    error: `scale` redeclared with a different name for a parameter
    v}

    No name is compared if either is declared by a C header.

    An attribute is on the first one, and the others can leave it out:

    {v
    [[noreturn]] void stop();
    void reset();

    void stop() {                     fine, and it is `noreturn`
        loop {
        }
    }

    [[noreturn]] void reset() {       error: `reset` redeclared with a new `noreturn` attribute
        loop {
        }
    }
    v} *)

val new_attribute :
  string ->
  Source.Span.t ->
  attribute:string ->
  first:first ->
  Source.Diagnostic.t
(** [new_attribute name span ~attribute ~first] is for a later declaration of
    [name], at [span], with an [attribute] that the first one does not have. It
    is for a type as well: a `.clm` defines the `type Error;` of its `.clmi`. *)

(** {1 A module against its module type} *)

type name_difference = {
  position : int;  (** of the parameter, counted from 1 *)
  earlier : string option;  (** its name in the first declaration *)
  later : string option;  (** its name in the later one *)
}
(** The first parameter whose name differs, where [None] is for a parameter
    without a name. *)

val first_name_difference :
  earlier:function_ -> later:function_ -> name_difference option
(** [first_name_difference ~earlier ~later] is the first parameter that [later]
    names otherwise than [earlier], by the rules of {!disagreements}. [Matching]
    uses it for a function of a module against the member of its module type,
    which is [earlier], as a `.clmi` is the first declaration of its `.clm`:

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
