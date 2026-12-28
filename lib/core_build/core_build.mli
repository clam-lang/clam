(** Makes the statements of Core, in the order in which they have to happen.

    In Core a statement does one step, with values that are already there. An
    expression of Clam takes several steps, so lowering one gives two things:
    the statements that have to happen first, and the value once they have. A
    ['a t] is those two together.

    {1 A value and the statements before it}

    {v
    int sum(int[] a, int[] b, size_t i, size_t j) {
        return a[i] + b[j];
    }
    v}

    Each side of the `+` is lowered to a [Core.operand t]. The value is on the
    bottom, and what it needs is on top. [let*] puts one after the other:

    {v
          a[i]                                b[j]
    +------------------------------+    +------------------------------+
    | %4 = #check_index(i, a.len)  |    | %5 = #check_index(j, b.len)  |
    |------------------------------|    |------------------------------|
    | a.ptr[%4]                    |    | b.ptr[%5]                    |
    +------------------------------+    +------------------------------+
                      \                     /
                       \                   /
                  +------------------------------+
                  | %4 = #check_index(i, a.len)  |
                  | %5 = #check_index(j, b.len)  |
                  |------------------------------|
                  | a.ptr[%4] + b.ptr[%5]        |
                  +------------------------------+
                            a[i] + b[j]
    v}

    The sum is one more step, a [Core.rvalue t]. To be used by the `return`, it
    has to be in a place, so {!operand} moves it into a temporary, %6. This is
    the Core of the function:

    {v
    unsigned long %4 = #check_index(i, a.len);
    unsigned long %5 = #check_index(j, b.len);
    int %6 = a.ptr[%4] + b.ptr[%5];
    return %6;
    v}

    {1 Holding a value}

    The value in a ['a t] is often not a number but a [Load], such as "what is
    in `a`". It is read where it is used, which is after the statements of
    whatever comes later. That goes wrong if one of those writes to `a`:

    {v
    int twice(int a) {
        return a + a++;
    }

    not held, wrong               held, which is what comes out
    ---------------------------   -----------------------------
                                  int %2 = a;
    int %1 = a;                   int %1 = a;
    a = %1 + 1;                   a = %1 + 1;
    int %3 = a + %1;              int %3 = %2 + %1;
              ^ already changed
    v}

    To hold a value is to copy it into a temporary before the later statements,
    as in %2. A value is held only if something after it writes, so `a + b`
    stays one statement. See {!section-order}. *)

type 'a t
(** A value, and the statements that have to happen before it is used. *)

(** {1 Putting them together} *)

val pure : 'a -> 'a t
(** [pure value] is [value], with no statements before it. *)

val ( let* ) : 'a t -> ('a -> 'b t) -> 'b t
(** [let* value = first in next] is the statements of [first] and then those of
    [next], with the value of [next]. Nothing is held: if [value] is a [Load],
    the statements of [next] can change what it gives. *)

val ( let+ ) : 'a t -> ('a -> 'b) -> 'b t
(** [let+ value = first in result] is the statements of [first], with the value
    [result]. It is for when [result] needs no statements of its own. *)

val all : 'a t list -> 'a list t
(** [all list] is the statements of each item of [list], one item after another,
    and the list of their values. Nothing is held. For operands that are
    evaluated from left to right, use {!in_order}. *)

val value : 'a t -> 'a
(** [value built] is the value of [built] alone, to look at, as to find its
    type. The statements of [built] are still needed before the value is used.
*)

val stmts : unit t -> Core.stmt list
(** [stmts built] is the statements of [built], the first one first. *)

(** {1 Names} *)

type counter
(** Gives each local and each label of a module a number of its own. They share
    one row of numbers, and a number can be taken and then not show in the
    result, so the numbers in the text of Core have gaps. *)

val counter : unit -> counter
(** [counter ()] is a new counter, whose first number is 0. *)

type supply
(** What a statement is made with: a counter, and the part of the source that
    the statement is for. Each statement of Core has that part as its [span], so
    that a warning of the C compiler can be shown in the `.clm`. *)

val supply : counter -> Source.Span.t -> supply
(** [supply counter span] takes numbers from [counter] and makes statements for
    the part [span] of the source. *)

val within : supply -> Source.Span.t -> supply
(** [within supply span] is [supply] for the smaller part [span] of the source.
    It takes its numbers from the same counter. *)

val span : supply -> Source.Span.t
(** [span supply] is the part of the source that [supply] is for. *)

val fresh : supply -> int
(** [fresh supply] is a number that nothing else from the counter has. *)

val variable : supply -> string option -> Core.slot -> Core.local
(** [variable supply name slot] is a new local that can be pointed to and
    written to at any time. [name] is only for people, and is [None] for the
    array of a slice literal and for a parameter without a name. *)

val temporary : supply -> Core.ty -> Core.local
(** [temporary supply ty] is a new local for the result of a step. It must get
    its value exactly once each time it is declared, and before it is read. The
    text of Core shows it as a number, as in `%4`. *)

val label : supply -> Core.label
(** [label supply] is a new name for a loop or a block, for a [Break]. *)

(** {1 Places}

    A place is a root, such as a local, and the steps that lead from it. For a
    `Node* p`:

    {v
    p.next.count        p --Deref--> *p --Member next--> p->next
                                 --Deref--> *p->next --Member count--> the int
    v} *)

val place_of_local : Core.local -> Core.place
(** [place_of_local local] is the whole of [local]. *)

val project : Core.place -> Core.projection list -> Core.place
(** [project place steps] is where [steps] lead from [place], the first one
    first. *)

(** {1 Slices}

    A slice is a struct with two members in Core, [ptr] and [len]. *)

val slice_pointer : Core.place -> Core.place
(** [slice_pointer slice] is the member of [slice] that points to the first
    element. *)

val slice_length : Core.place -> Core.place
(** [slice_length slice] is the member of [slice] that says how many elements
    there are, a [size_t]. *)

val slice :
  element:Core.slot -> pointer:'part -> length:'part -> 'part Core.aggregate
(** [slice ~element ~pointer ~length] is a new slice of [length] elements that
    starts at [pointer]. [element] is what each element holds. *)

(** {1 Statements} *)

val stmt : supply -> Core.stmt_kind -> Core.stmt
(** [stmt supply kind] is a statement for the part of the source that [supply]
    is for. *)

val emit : supply -> Core.stmt_kind -> unit t
(** [emit supply kind] is one new statement, and no value. *)

val of_stmts : Core.stmt list -> unit t
(** [of_stmts stmts] is [stmts], which are already made, and no value. *)

val if_ : supply -> Core.operand -> then_:unit t -> else_:unit t -> unit t
(** [if_ supply condition ~then_ ~else_] is an [If] on [condition]. It is for a
    branch inside an expression, such as `?:`, where the arms are not blocks of
    the program.

    What {!hoisted} finds in the arms is declared in front of the [If]. An array
    of a slice literal then lasts as long as the block that it is written in:

    {v
    int first(bool b, int n) {
        int[] xs = b ? (int[]){ n, 2 } : (int[]){ 3 };
        return xs[0];
    }

    int[] xs;
    int[] %7;
    int[2] %3;                              from the first arm
    int[1] %5;                              from the second arm
    if (b) {
      %3 = (int[2]){n, 2};
      int* %4 = &%3[0];
      %7 = (int[]){.ptr = %4, .len = 2};
    } else {
      %5 = (int[1]){3};
      int* %6 = &%5[0];
      %7 = (int[]){.ptr = %6, .len = 1};
    }
    xs = %7;                                points to %3 or %5, still there
    v} *)

val hoisted : Core.stmt list -> Core.stmt list * Core.stmt list
(** [hoisted stmts] is the statements of [stmts] that declare a variable without
    a value, and then the others, both in order. The first list can be moved in
    front of a branch or a loop, as such a declaration does nothing but say how
    long the variable lasts.

    A temporary is not among them. Nothing points to one, so it does not have to
    last. What is inside another statement is not looked at. *)

(** {1 Values}

    Each of these gives a value the form that the next step needs. Only
    {!declare} always makes a temporary. *)

val declare : supply -> Core.rvalue -> Core.local t
(** [declare supply rvalue] is a new temporary with the result of [rvalue]. *)

val operand : supply -> Core.rvalue -> Core.operand t
(** [operand supply rvalue] is the result of [rvalue], as a value that another
    step can use. `a + b` is moved into a temporary. A [Use] is an operand
    already and stays as it is, as for `a` or `3`. *)

val place : supply -> Core.operand -> Core.place t
(** [place supply operand] is where the value of [operand] is. A [Load] has a
    place, and a constant is put in a temporary. *)

val index : supply -> Core.operand -> Core.index t
(** [index supply operand] is [operand] as an index into an array. An index is
    an integer constant or a whole local, so `p.x` is first copied into a
    temporary. *)

(** {1:order Order}

    Clam evaluates from left to right. These keep a value as it was when its
    turn came, although it is used later. {!hold} and {!hold_place} make the
    copy. {!hold_if_writes}, {!both} and {!in_order} decide whether one is
    needed: only if a statement that comes later can write.

    {v
    int f(int a, int b) { return a + b; }      a is not held: nothing writes
    int f(int a) { return a + a++; }           a is held: a++ writes
    int f(int a) { return a++ + a; }           a++ is not: nothing writes later
    int f(int a) { return a * 2 + a++; }       a * 2 is not copied again: it is
                                               in a temporary, as every step is
    v}

    These count as a write: an assignment to anything but a temporary, a call, a
    write to what is `volatile`, any loop, block or `switch`, and the address of
    what a C header declares, as that can be a macro. An [If] made by {!if_}
    counts only if one of its arms writes. What is written is not compared with
    what is read. *)

val hold : supply -> Core.operand -> Core.operand t
(** [hold supply operand] is the value that [operand] has now, whatever is
    written later. It is copied into a temporary, unless it is a constant or in
    a temporary already. *)

val hold_place : supply -> Core.place -> Core.place t
(** [hold_place supply place] is the place that [place] is now, whatever is
    written later. It is for the left side of an assignment. What is in the
    place can still change, but not which place it is:

    {v
    type Node = struct {
        int count;
        Node* next;
    };
    int advance(Node** p) {
        *p = p.next;
        return 1;
    }
    void f(Node* p) {
        p.next.count = advance(&p);
    }

    Node* %4 = p->next;           the last pointer on the way is held
    Node** %2 = &p;
    int %3 = advance(%2);         changes p
    %4->count = %3;               still the node that was found first
    v}

    It holds the last pointer or slice that leads to the place, and each index
    after it that is a variable. A place that is reached through no pointer, as
    `a.x`, needs no copy. *)

val hold_if_writes : later:'b t -> ('a -> 'a t) -> 'a t -> 'a t
(** [hold_if_writes ~later hold value] is [value], passed to [hold] if [later]
    writes anything. [later] is only looked at: its statements are not in the
    result, and have to be put after it.

    It is for when [value] is used in between, as in `x += y`: the place of `x`
    is held if `y` writes, and what is in it is read before `y`. *)

val both : hold:('a -> 'a t) -> 'a t -> 'b t -> ('a * 'b) t
(** [both ~hold first second] is the statements of [first] and then those of
    [second], with both values. The value of [first] is passed to [hold] if
    [second] writes anything.

    [hold] is {!hold} for the operands of `+`, and {!hold_place} for the place
    that is assigned to. *)

val in_order : supply -> Core.operand t list -> Core.operand list t
(** [in_order supply operands] is the operands of one operation, evaluated from
    left to right. Each is held if any operand after it writes anything:

    {v
    int next(int* n) {
        *n += 1;
        return *n;
    }
    int add(int a, int b, int c) {
        return a + b + c;
    }
    int g(int x) {
        return add(x, next(&x), x);
    }

    int %14 = x;                  the first x is held: next(&x) comes after it
    int* %12 = &x;
    int %13 = next(%12);
    int %15 = add(%14, %13, x);   the last x is not: nothing comes after it
    return %15;
    v} *)
