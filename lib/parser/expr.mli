(** Expressions: `a + b * c`, `f(x).y[0]`, `(T)x`, [{ 1, 2 }].

    {1 Which operator goes first}

    Each operator with two sides has a level. A higher one binds tighter:

    {v
    13  * / %            9  == !=           5  &&
    12  + -              8  &               4  ||
    11  << >>            7  ^               3  ??
    10  < > <= >=        6  |               2  ? :
    v}

    [expr_at st level] reads an expression whose operators are all of [level] or
    higher, and stops at a lower one. For the right side of an operator it calls
    itself with a level one higher. This is `a + b * c;`:

    {v
    expr_at 1
      | reads a
      | `+` is 12, and 1 allows it: a is its left side
      +--> expr_at 13, for the right side
      |      | reads b
      |      | `*` is 13, and 13 allows it: b is its left side
      |      +--> expr_at 14 reads c, and stops at the `;`
      |      | this is b * c
      | this is a + (b * c)
      | `;` is no operator: done
    v}

    In `a - b - c` the right side of the first `-` is read with 13. It stops at
    the second `-`, which is 12, so the first is complete before the second
    starts: `(a - b) - c`. For `??` and `? :` the right side is read with their
    own level, so `a ?? b ?? c` is `a ?? (b ?? c)`.

    That `a` is the left side of a `+` is known only after it is read. It gets
    its parent then, with [Machinery.open_before].

    {1 Parentheses}

    What `(` starts is not known until later either. The parser looks at what is
    after the `)`, and at whether what is inside could be a type:

    {v
    (a + b)       EParen
    (int)x        ECast        only a type starts with `int`
    (T)x          ECast        a name cannot follow an expression
    (T){ 1 }      ECompound    neither can a brace
    (a) - b       EBinary      as C reads it when `a` is a variable
    (T)(x)        ECall        as C reads it when `T` is a function
    v}

    The last two can turn out to be casts, when the name is a type. Then the
    phase [Check] makes the call a cast, and reports the other.

    {1 Assignments}

    An assignment is a statement and has no value. The operators `=`, `+=` and
    so on have level 1 here only to be reported where an expression must be, as
    in `a = b = 1;`. *)

module Make (_ : Grammar_intf.TYPES) : Grammar_intf.EXPR
