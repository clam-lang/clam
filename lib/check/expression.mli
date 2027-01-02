(** Checks expressions: it finds the type of each one, and turns it into a node
    of the typed tree.

    {1 Four ways to check an expression}

    What is around an expression says whether it must have a certain type. This
    program has each case:

    {v
    void done() {}

    long scale(int n) {
        long big = n;          expr:            a long is required
        big = n * 2;           expr_opt:        a long is required
        auto twice = n * 2;    infer_non_void:  any type but void
        done();                infer:           any type
        return big;            expr:            a long is required
    }
    v}

    The type is either required by the caller or found from the expression. A
    part of the syntax tree is an [Ast.expr option], as it can be missing in a
    broken program, so there is a function for each:

    {v
                                Ast.expr         Ast.expr option
    ------------------------    -------------    -----------------
    a type is required          expr             expr_opt
    the type is found           infer            infer_opt
    found, and not void                          infer_non_void
    v}

    [expr] finds the type too, for most expressions, and then makes the value
    one of the type required. Only braces and `?:` are different: a braced
    initializer has no type of its own, so the required type is passed down to
    it.

    {1 Conversions in the tree}

    The typed tree has every conversion in it, also where the program has none.
    `long big = n;` finds an `int` and needs a `long`. A number is changed by a
    [Convert]:

    {v
    found                         as the long that is required

                                  Convert : long
                                    |
    Load (Variable n) : int       Load (Variable n) : int
    v}

    A pointer or a slice is not changed, only seen as another type. That is a
    [Coerce], as for `int*? seen = p;` where `p` is an `int*`:

    {v
                                  Coerce : int*?
                                    |
    Load (Variable p) : int*      Load (Variable p) : int*
    v}

    An array becomes a slice of all of it, as for `int[] all = xs;` where `xs`
    is an `int[3]`. The array itself is not read:

    {v
    Load (Variable xs) : int[3]   Part : int[]
                                    base: In_array (Variable xs), length 3
                                    low, high: none
    v}

    An operator converts its operands to one type, by the rules of C. This is `w
    * h` for an `int w` and a `float h`, where a `double` is returned:

    {v
    Convert : double
      |
    Arith Mul : float
      |-- Convert : float
      |     |
      |   Load (Variable w) : int
      |
      +-- Load (Variable h) : float
    v}

    So no later phase has to know the rules for conversions.

    {1 A part that is missing}

    What takes an [Ast.expr option] gives [State.invalid] for [None]. The parser
    has reported the part that is missing. [~within] is the span of what it is
    missing from. *)

val expr : State.t -> expected:Ty.t -> Ast.expr -> Typed.expr
(** [expr st ~expected e] is [e] as a value of the type [expected]. If it has
    another type and does not convert without a cast, that is reported.

    With an [expected] of [Error] every type is accepted. That is for checking
    what is in [e] where the type it needs is not known. *)

(** An expression where a type is required. *)
type unconverted =
  | As_required of Typed.expr  (** of the type that is required *)
  | Number of Typed.expr
      (** a number of another type, which is not converted: the `double` of
          `float f = 0.1;` *)

val unconverted_expr : State.t -> expected:Ty.t -> Ast.expr -> unconverted
(** [unconverted_expr st ~expected e] is [e] as [expr] gives it, but a number
    that [expr] would convert to the type [expected] is left as it is written.
    So nothing is said about a number that does not fit, as the 300 of `unsigned
    char c = 300;`. *)

val required_integer :
  State.t ->
  Ast.expr ->
  written_as:Ty.t ->
  Typed.expr ->
  (Typed.constant, Constant.error) result
(** [required_integer st e ~written_as value] is the value of [e], which must be
    an integer constant expression, as the length of an array and the label of a
    `case` are: {!Constant.required} and then {!Constant_operands.check}.
    [value] is [e] as it was checked, and [written_as] is the type that [e] had
    before it was converted: `int` for a label `3` where the operand of the
    `switch` is a `long`. *)

val literal_of : Source.Span.t -> Interface.constant -> Typed.expr
(** [literal_of span constant] is [constant] as the literal that a use of its
    name at [span] stands for. *)

val expr_opt :
  State.t ->
  within:Source.Span.t ->
  expected:Ty.t ->
  Ast.expr option ->
  Typed.expr
(** [expr_opt st ~within ~expected e] is as [expr], for a part that can be
    missing from the tree. *)

val infer : State.t -> Ast.expr -> Typed.expr
(** [infer st e] is [e] with the type that it has by itself, where nothing
    around it requires one. The type can be `void`. A braced initializer is an
    error here, as nothing says what type it is of. *)

val infer_opt : State.t -> within:Source.Span.t -> Ast.expr option -> Typed.expr
(** [infer_opt st ~within e] is as [infer], for a part that can be missing from
    the tree. *)

val ignored : State.t -> Ast.expr -> Typed.expr
(** [ignored st e] is [infer st e] for an [e] whose value nothing uses, as it is
    a whole statement. It warns of each call in [e] with a result that must be
    used:

    {v
    [[nodiscard]] extern int next();

    next();                     a warning
    (void)next();               none: the cast uses it
    next() > 1 ? next() : 0;    a warning for the second call
    v} *)

val infer_non_void :
  State.t -> within:Source.Span.t -> Ast.expr option -> Typed.expr
(** [infer_non_void st ~within e] is as [infer_opt], but reports an [e] of type
    `void`. It is for `auto x = e;` and what else needs a value of any type. *)

(** {1 Conditions} *)

type outcomes = { holds : Flow.facts; fails : Flow.facts }
(** What is known where a condition holds, and where it does not. *)

val condition :
  State.t -> within:Source.Span.t -> Ast.expr option -> Typed.expr * outcomes
(** [condition st ~within e] is [e] used as true or false, and what is then
    known on each side. The caller says from which side control goes on, with
    [Flow.go_on] or [Flow.branch].

    `&&` and `||` evaluate their right side only from one outcome of the left.
    This is `p != nullptr && *p > 0` for an `int*? p`:

    {v
                 p != nullptr
                 /          \
              fails        holds            p is not null
                |            |
                |          *p > 0           so *p is allowed
                |          /    \
                |       fails   holds       p is not null
                 \       /        |
                  either          |
                    |             |
                  fails         holds
    v}

    `||` is the mirror image: its right side is for where the left one fails,
    and where the whole fails, both have failed. `!` swaps the two outcomes. So
    after `if (p == nullptr || !on) return 0;` it is known that `p` is not null.
*)

val simple_outcomes : State.t -> Typed.expr -> outcomes
(** [simple_outcomes st condition] is what is known on each side of [condition],
    which has no `&&`, `||` or `!` at its top. It learns something from three
    forms. `p` is a local variable or a parameter that is an optional, is not
    `volatile` and never has its address taken:

    {v
    condition          where it holds       where it fails
    p != nullptr       p is not null
    p == nullptr                            p is not null
    p                  p is not null
    v} *)

(** {1 Assignments} *)

val target : State.t -> Ast.expr -> (Typed.accessed * Ty.t) option
(** [target st e] is the place that [e] names, for `e = ...;`, and the type of
    what it takes. A variable alone is not read, so it need not have a value
    yet. It is [None] when [e] was reported: it is in no place, or is `const`.
*)

val target_to_update : State.t -> Ast.expr -> (Typed.accessed * Ty.t) option
(** [target_to_update st e] is as [target], for `e += 1` and `e++`, which read
    the place before they assign to it. A variable that may have no value is
    reported. *)

type side = { written : Ast.expr; value : Typed.expr }
(** An operand of a binary operator: as it is written, for messages, and as it
    was checked. *)

type operation = {
  lhs : Typed.expr;
  rhs : Typed.expr;
  computed_in : Ty.t;  (** the type of the result *)
}
(** The two operands of an operator after their conversion. *)

val operation :
  State.t ->
  Operator.arith ->
  side ->
  side ->
  at:Source.Span.t ->
  operation option
(** [operation st op lhs rhs ~at] is the operands of [lhs op rhs] as C converts
    them. A shift promotes each by itself. Any other operator brings both to one
    type, by the usual arithmetic conversions:

    {v
    operands              converted             computed_in
    int * float           float * float         float
    char + char           int + int             int
    char << long          int << long           int
    v}

    [at] is the operator. It is [None] if a side is not a number, which is
    reported. *)

val promote : Typed.expr -> at:Source.Span.t -> Typed.expr
(** [promote value ~at] is [value] after C's integer promotions, which make a
    `char`, a `short` or a `bool` an `int`. A bit-field is promoted by its
    width: an `unsigned mode : 3` becomes an `int`, as that has all of its
    values. *)

val require : State.t -> Ast.expr -> expected:Ty.t -> Typed.expr -> Typed.expr
(** [require st e ~expected found] is [found], which is what [e] was checked to
    be, as a value of the type [expected]. It adds the [Convert] or the [Coerce]
    shown above. It reports a type that does not convert, and a constant that
    does not fit:

    {v unsigned char c = 300; v}

    {v error: constant does not fit in `unsigned char` v} *)

val selection :
  State.t ->
  within:Source.Span.t ->
  Ast.expr option ->
  Typed.expr * Ty.slot option
(** [selection st ~within e] is what a `switch (e)` is on, of any type, and the
    access to the place it is in, if it is in one. `case .circle( *r ):` needs
    the second: it makes `r` a pointer into that place, which is a `const
    float*` if the place is `const`. *)

(** {1 Members} *)

type found = {
  through : (Typed.member * Ty.slot) list;
      (** the anonymous members it is in, the outermost first *)
  member : Typed.member;
  slot : Ty.slot;  (** what the member holds *)
  body_id : Ty.Body_id.t;
      (** the struct or union that has [member]: the inner one, for a member of
          an anonymous struct *)
}
(** A member that was looked up by its name. *)

val assigned :
  State.t ->
  within:Source.Span.t ->
  Typed.place ->
  expected:Ty.t ->
  at:Source.Span.t ->
  Ast.expr option ->
  Typed.expr
(** [assigned st ~within place ~expected ~at e] is [e] as {!expr_opt} has it,
    for `place = e;`. If [place] is a bit-field without every value of its type,
    this adds an [In_range], which checks that the value is one that it has.
    [at] is what a failed check points to.

    An integer is checked before it is converted to the type of the bit-field:

    {v
    type Flags = struct { unsigned char level : 3; };
    void put(Flags* f, int n) {
        f.level = n;                      Convert (In_range n)
        f.level = (unsigned char)n;       In_range (Convert n)
    }
    v}

    If `n` is 256, the first fails. The second stores 0, as the cast says that
    only the low 8 bits are meant. *)

val find_member : State.t -> Ty.Body_id.t -> string -> found option
(** [find_member st id name] is the member [name] of the struct or union [id],
    or the case [name] of an enum union. It also looks in anonymous members:

    {v
    type Value = struct {
        int kind;
        union { int whole; float real; };
    };
    v}

    For `real`, [through] has the anonymous union. For `kind` it is empty. *)

val note_member : State.t -> Token.t -> found option -> unit
(** [note_member st name found] notes that [name], as the `x` of `copy.x` or the
    `number` of `case .number(n):`, stands for the member that [found] is, for
    the language server. It does nothing for [None]. *)

val typed_member : int -> Ty.member -> Typed.member
(** [typed_member index member] is [member] in the typed tree, where [index] is
    its place among all the members of its struct, padding included. *)
