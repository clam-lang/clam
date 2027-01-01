(** Looking ahead over the tokens without reading them: where a type ends, and
    whether a statement begins as a declaration.

    {1 The problem}

    A name can start a type or an expression, and the parser does not know which
    names are types. The two can look the same for any number of tokens:

    {v
    T[4] buf;           declares buf
    xs[4] = 1;          assigns to an element of xs
    v}

    They differ only after the closing bracket. The parser never goes back to
    try something else, so it has to know what it is reading before it starts.
    This module looks ahead and tells it:

    {v
    position   0   1   2   3   4    5
               T   [   4   ]   buf  ;
               +-- type ---+   |    |
                               a name, and then `;`: a declaration

               xs  [   4   ]   =    1
               +-- type ---+   |
                               no name: an expression
    v}

    The parser then reads the statement once, as what it is. A scan here only
    looks: it reads no token, adds nothing to the tree and reports nothing.

    {1 The rule}

    A statement that starts with a name is a declaration when it begins with a
    type, then a name, then `=`, `;` or `,`:

    {v
    T * x;              declaration
    foo(a, b) * c;      declaration: c is a pointer to a function
    a < b > c;          declaration: c is an a<b>
    a ? b = c : d;      declaration of b, an a?, and then an error at the `:`

    a * b + c;          expression: `+` is after the name
    T (x);              expression: no name is after the type
    a < b && c > d;     expression: no type starts here
    v}

    It goes by the tokens alone. `a * b;` is a declaration also where `a` is a
    variable, and the phases after the parser then say what is wrong. So what a
    file parses to never depends on another file, or on a declaration above.

    [docs/internals/parser.md] lists every place that uses this module. *)

(** How much of a type's text could also be read as an expression. When all of
    it could, the parser may keep both readings, in a [TypeOrExpr] node, for
    name resolution to choose from.

    {v
    text              shape          as a type               as an expression
    ----------------  -------------  ----------------------  ------------------
    T*, const T       Type_only      a pointer, a const T    none
    Vec<int>, int     Type_only      a Vec of int, an int    none
    f(int)            Type_only      a function of an int    none
    T, m::T           Name_like      the type T              the variable T
    T[3]              Name_like      an array of 3 T         an element of T
    f(x)              Call_like      a function of an x      a call
    a * (b)           Operator_like  a function of a b       a product
    v} *)
type shape =
  | Type_only  (** [T*], [const T], [Vec<int>], [unsigned]: only a type *)
  | Name_like  (** a path, then [[e]] any number of times *)
  | Call_like
      (** a path with [(a, b)] somewhere after it: a function type, or a call *)
  | Operator_like
      (** The same with `a *` or `a < b >` before parentheses, or with a
          parameter `b * c`: [a * (b)], [f(b * c)], [a < b > (c)]. It can be a
          function type, or an expression with these operators. No node has both
          readings. *)

type scanned = { stop : int; shape : shape }
(** A type that ends before the token at [stop]. *)

val type_ : Machinery.state -> int -> scanned option
(** [type_ st position] is the type that starts at [position]: the longest text
    there that the grammar of types accepts. For `T[4] buf;` it is
    [{ stop = 4; shape = Name_like }].

    It is [None] when there is none, as at `1 + 2`. It is also [None] when the
    text goes on after a type in a way that no type does: in `f(1)` the
    parentheses hold no parameter, and in `xs[a..b]` the brackets hold no
    length, so these are expressions.

    What is between square brackets, in the body of a [struct], [union] or
    [enum], and in the parentheses of [typeof], [_Atomic] and [_BitInt] is
    skipped to the closing bracket and not checked, but for a `..` in square
    brackets. *)

val type_before :
  Machinery.state -> int -> stop:(Token.kind -> bool) -> scanned option
(** [type_before st position ~stop] is [type_ st position] when a token that
    [stop] holds for follows the type, and [None] when another does.

    For `sizeof(a * b)` it is asked for a type before a `)`. There is the type
    `a *`, but a `b` follows it, so the operand is an expression. *)

val begins_declaration : Machinery.state -> int -> bool
(** [begins_declaration st position] is whether a statement that starts with a
    name at [position] is a declaration: it begins with a type, then a name,
    then [=], [;] or [,].

    Two beginnings that no expression has are taken for declarations too, to be
    reported as what they are: C's array declarator after two names in a row,
    [T xs[3]], and a function definition, [T f(U x) {] or [T f<U>(U x) {]. *)

val infers_type : Machinery.state -> int -> bool
(** [infers_type st position] is whether a declaration that starts at [position]
    has `auto` for its type: before its name there is an `auto` and otherwise
    only storage classes, `alignas` and qualifiers, and after it [=], [;] or
    [,].

    It is true for `auto x = 1;` and `const static auto x = 1;`. It is false for
    `auto const int x = 1;`, which has a type, and for `auto* x = 1;`. *)

val attributes_end : Machinery.state -> int -> int option
(** [attributes_end st position] is where the attribute specifiers that start at
    [position] end, going by their brackets. For `[[a, b(c)]] int x;` at 0 it is
    10, the position of `int`.

    It is [position] when none starts there, and [None] when one is not closed.
*)
