(** What the operands of an integer constant expression can be. {!Constant}
    finds the value of an expression, and this says whether the expression is
    allowed where an integer constant is needed, which is another question:

    {v
    constexpr int SIDE = (int)(1.5 + 2);     3: fine
    int[(int)(1.5 + 2)] xs = {};             3, and not allowed
    int[SIDE] ys = {};                       fine
    v}

    The length of an array, an enumerator, the width of a bit-field, the index
    of a designator and the label of a `case` are integer constant expressions
    (C23, 6.6), which compute with integers only. A floating literal can be in
    one as the operand of a cast to an integer type, as in `(int)2.5`, and
    nowhere else. That is the rule of clang under `-pedantic-errors`. C23 also
    allows `(int)HALF`, for a `constexpr double HALF`, and clang does not.

    The rule is about what is written in Clam. A macro of a C header counts as
    its value, whatever is in it: nobody can edit the headers of the system. *)

type cast = { into : Ty.t; operand : Ast.expr }
(** `(into)operand` *)

type name =
  | Constant of Interface.constant
  | Function of { name : string; constexpr : Interface.constexpr }
  | Variable  (** or a macro of a C header that is evaluated at each use *)
  | Other  (** a type, or no name *)

type names = {
  named : Ast.expr -> name;  (** what an expression names, if it is a name *)
  cast : Ast.expr -> cast option;
      (** the cast that an expression is, if it is one. `(T)(x)` can also be a
          call, which the parser cannot tell. *)
  has_value : cast -> bool;
      (** whether a cast of a floating literal to an integer type has a value:
          `(int)1e300` has none *)
}
(** What is known of the names in an expression. *)

val check : names -> whole:Ty.t -> Ast.expr -> (unit, Constant.error) result
(** [check names ~whole e] is an [Error] with the first operand of [e] that
    cannot be in an integer constant expression. {!Constant.required} has found
    the value of [e], and [whole] is its type.

    {v
    int[(int)2.5] a = {};              Ok
    int[(int)-2.5 + 4] b = {};         2.5 is a Floating_operand
    int[1 || 0.5 > 0] c = {};          0.5 is one, also if it is not evaluated
    int[HALF > 0] d = {};              so is HALF, a `constexpr double`
    int[1 || (int)1e300] e = {};       (int)1e300 Does_not_fit
    int[(int)own::HALF + 1] f = {};    Ok, for `#define HALF (1.0 / 2)`
    int[1 || "abc"[1]] g = {};         "abc"[1] is Not_a_constant
    int[1 || plain(1)] h = {};         plain(1) is Not_constexpr "plain"
    int[twice(1)] i = {};              Ok, for a `constexpr` function
    v}

    What is not evaluated has to be made of what has a value where it is
    evaluated. So a variable, an element, a member, `*p` and `n++` are
    [Not_a_constant]. One of these is found before a floating operand, which has
    a help that works only without them.

    It looks at the syntax, as the typed tree has only `2` for `(int)2.5`. C has
    no `constexpr` functions, so a call of one is a value if its arguments are,
    which can also be floating numbers and pointers. So is `p ?? q`. A macro
    that C has no constant for, as `(0.0 / 0.0)`, is [Not_a_constant]. *)
