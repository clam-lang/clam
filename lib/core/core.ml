(** A small typed language between the typed tree and the C. `Lower` makes it,
    `Mono` puts what a module is made from in its place, {!Core_check} can check
    it, and `C_backend` writes it as C.

    Core has no sugar and is flat: a statement does one thing, with values that
    are already there. So the order of the statements is the order in which
    everything happens, and nothing about it is left for C to decide.

    {1 One program in three languages}

    This is `add.clm`:

    {v
    int add(int[] a, int i) {
        return a[i] + 1;
    }
    v}

    In Core, as `clamc --emit-core` prints it, each step is a statement:

    {v
    int add(int[] a, int i) {
      unsigned long %2 = #check_index(i, a.len);     the check of a[i]
      int %3 = a.ptr[%2] + 1;                        the addition
      return %3;
    }
    v}

    `%2` and `%3` are temporaries, which are not in the source. The C has a line
    for each statement (the longest is broken here, and the start of the file is
    left out):

    {v
    int clam_add_34ec78fc_add(struct clam_slice_int clam_0_a, int clam_1_i)
    {
        unsigned long clam_2_tmp =
            clam_index_signed(clam_1_i, clam_0_a.clam_1, clam_file, 2, 13);
        int clam_3_tmp = clam_add_int(clam_0_a.clam_0[clam_2_tmp], 1, clam_file, 2, 17);
        return clam_3_tmp;
    }
    v}

    `2, 13` is the line and the column to name if the check fails. An addition
    is checked too, for an overflow, although its text in Core is only `+`.

    {1 The parts of a statement}

    {v
    int %3 = a.ptr[%2] + 1;
             ---------          a place: where a value is
             ---------   -      two operands: the value there, and a constant
             -------------      an rvalue: one step, which makes a new value
    -----------------------     a statement: it puts that value in %3
    v}

    - An {!operand} is a value that is already there. To use one cannot fail.
    - An {!rvalue} makes a new value from operands, in one step. It can fail a
      check, which stops the program.
    - A {!stmt} has at most one rvalue. The statement [Fail] has none: it stops
      the program where a check has failed already.

    An rvalue has no other rvalue inside it, so `a[i] + 1` has to become two
    statements.

    {1 Places}

    A {!place} is a variable, its root, and the steps that lead on from there,
    its projections. Clam's `p.next.count` follows two pointers:

    {v
    type Node = struct { int count; Node* next; int[4] xs; };

    int step(Node* p, int i) {
        p.next.count = 3;
        return p.next.xs[i];
    }
    v}

    Core writes the first statement as `p->next->count = 3;`, and has it as the
    root `p` with four projections:

    {v
       p                a Node                  a Node
    +-----+  Deref    +--------+             +--------+
    |  o--|---------->| count  |   Deref +-->| count  |<-- the place
    +-----+           +--------+         |   +--------+    Member count
                      | next o-|---------+   | next   |
        Member next   +--------+             +--------+
                      | xs     |             | xs     |
                      +--------+             +--------+

    root     p
    Deref    *p                 the first Node
    Member   p->next            its pointer to the second
    Deref    *p->next           the second Node
    Member   p->next->count     its member
    v}

    To find a place cannot fail, as the checks are statements before it: the
    `return` becomes

    {v
    unsigned long %2 = #check_index(i, 4);
    return p->next->xs[%2];
    v} *)

type position = Source.Lines.position
(** The line and the column that a failed check names. *)

(** {1 Types} *)

(** The type of a value. The enums and the optionals of Clam are not here: an
    enum is an [Integer], and `T*?` is the same [Pointer] as `T*`. *)
type ty =
  | Integer of Integer.t
  | Floating of Floating.t
  | Bool
  | Void  (** the empty struct, which has one value and no size *)
  | Pointer of pointer
      (** may be null; the checker has kept nulls away. One to [Void] is C's
          untyped pointer, `void*`. *)
  | Function_pointer of signature  (** as `int(int, int)*`. It may be null. *)
  | Adt of Symbol.Body_id.t
      (** a struct, a union or an enum union. Its members are in the [adts] of
          the module. *)
  | Abstract of Symbol.t
      (** the type of that name in another module, whose interface has only
          `type Stack;` and does not say what it is. Only a pointer to one is a
          value here. {!Mono} puts the type itself in its place. *)
  | Array of { element : ty; length : int }
      (** Its elements have the access of the slot that it is in: those of a
          `const int[2]` are `const`. *)
  | Slice of slice
      (** `int[]`: a struct of a pointer to the first element, `ptr`, and a
          `size_t`, `len`. It has no declaration, as it is the same type in
          every module. *)

and pointer = {
  pointee : ty;
  access : Qualifier.access;
      (** to what it points to, through it: `const int*` may only read *)
  alignment : Qualifier.alignment;  (** of what it points to *)
  aliasing : Qualifier.aliasing;  (** whether it is `restrict` *)
}

and slice = {
  element : ty;
  access : Qualifier.access;
  alignment : Qualifier.alignment;
}
(** The [access] is to the elements, through the slice, and the [alignment] is
    that of each. *)

and slot = {
  ty : ty;
  access : Qualifier.access;
  alignment : Qualifier.alignment;
}
(** What a place can hold, where a place is a variable, a member or an element.
    The [access] is to the place itself, so only the second `const` here is in
    it:

    {v
    const int* p      ty is a Pointer with a const access; p can change
    int* const p      ty is a Pointer to an int; the access of the slot is const
    v}

    The [alignment] is of the place too, and it is [Own] unless a typedef of a C
    header gives another one. The text has it as `alignas(16) int* p`, for a `p`
    that is at a multiple of 16.

    The value in a slot has the type without a `restrict` of its own, as a copy
    of what is `restrict` is not. *)

and signature = { params : ty iarray; result : ty; is_variadic : bool }

(** {1 Names} *)

type local = {
  index : int;  (** unique in a function: the 3 of `%3` *)
  kind : local_kind;
  slot : slot;
}
(** A parameter, a variable of a function, or a temporary.

    Only a parameter can be `const`. The `const int x = n * 2;` of a program is
    an `int x;` here and then an assignment, which gives it its first value.
    `Check` has already seen to it that the program has no other assignment to
    it. *)

(** A variable can change at any time, and a temporary cannot. So [Lower] can
    use a temporary later without a copy. *)
and local_kind =
  | Variable of string option
      (** Something can point to it, and it can be written at any time. The name
          is for people: a parameter can have none, and the array of a slice
          literal has none. *)
  | Temporary
      (** gets its value once each time it is declared, before it is read, and
          nothing points to it *)

(** A function or a variable of a module, or something from C. *)
type global =
  | Native of Symbol.t  (** of a Clam module: this one or another *)
  | C_symbol of { name : string; never_returns : bool }
      (** a function or variable of that name in C, which the program declares
          itself: `extern int putchar(int c);`. Its text is `extern::putchar`.

          [never_returns] is for a function that is declared `noreturn`. C wants
          each file that declares the function to say so. *)
  | Header_function of string
      (** a function that a C header declares. Its text is `header::abs`. *)
  | Header_variable of { name : string; slot : slot }
      (** a variable of a C header, or a macro that stands for a place, as
          `errno` *)
  | Header_macro of string
      (** a macro that stands for a value which is not a constant, as `NEXT` if
          a header defines it as `(next())`. It can only be called, with no
          arguments, which evaluates it: `int %2 = header::NEXT();`. A macro for
          a constant, as 10, is an [Integer_value]. *)

type member = {
  index : int;  (** from 0, among the members or cases *)
  name : string option;  (** for people *)
  is_bit_field : bool;
}
(** Which member of a struct or a union, or which case of an enum union. In
    [struct { int x; int y; }], the member `y` has the index 1. *)

(** {1 Values that are already there} *)

(** A value that is known when the program is compiled. Where the text of Core
    is not that of Clam, it is given here.

    It is an operand: a number, a `bool`, a null pointer, a pointer to a
    function or to text, an alignment, or a value with only zeros in it. What a
    [Typed.constant] can be besides, an address of a variable or an aggregate,
    is a [static], which only a module's variable starts as. An
    [Interface.constant] never reaches Core: `Check` has put its value in place
    of each use, and `Lower` makes that an [Integer_value] or the like
    (`lib/lower/constant.ml`):

    {v
    constexpr long LIMIT = 64;
    long next(long n) { return n + LIMIT; }      long %1 = n + 64;
    v} *)
type constant =
  | Integer_value of { ty : Integer.t; value : Z.t }
      (** The text does not show the type: `5` is also a `long`. *)
  | Floating_value of { ty : Floating.t; value : Floating.value }
      (** in hexadecimal, which is exact: `1.5` is `0x1.8p+0` *)
  | Bool_value of bool
  | Null of ty  (** `nullptr`, of this pointer type *)
  | Function of { global : global; signature : signature }
      (** a pointer to it: `&f`. As what a [Call] calls, it is only `f`. *)
  | Text of { element : Integer.t; units : int iarray }
      (** `c"hi"`: a pointer to the first of these units, which last as long as
          the program and have a zero after them. [units] does not have the
          zero. It is an array, so that the evaluator reads a unit at once. *)
  | Zero of ty
      (** an array, a struct, a union or [Void] with only zeros in it, as
          [(Point){}] *)
  | Align_of of slot
      (** a `size_t`, `alignof(int)`: what the address of such a place is a
          multiple of. An empty slice has it as the address that it points to,
          as that is aligned for its elements and not null. *)

(** Which bound a [Check_bound] checks. For `xs[1..n]`, the end `n` is checked
    first, against the length, and then the start 1 against that end:

    {v
    unsigned long %24 = #check_slice_end(n, xs.len);
    unsigned long %25 = #check_slice_start(1, %24);
    v}

    A position must not be greater than the limit, or for an [Index] not even
    equal to it. *)
type bound_kind =
  | Index  (** `#check_index(i, a.len)` *)
  | Slice_end  (** against the length *)
  | Slice_start  (** against the end of the slice *)

(** Why a [Fail] is reached. *)
type failure =
  | No_enumerator
      (** `#to_enum(Color, n)`, where no enumerator of `Color` is `n` *)
  | No_case
      (** a `switch` on an enum or an enum union, whose value has no `case` *)
  | Returned
      (** after a call of a function that is `noreturn`, as `exit`. It says that
          the code after the call is not reached, which the type of the function
          does not. *)

(** Where a place starts.

    A place has its type in it where its parts do not give one, and so has an
    {!rvalue}. {!Core_type} works out the others. *)
type root = Local of local | Global of { global : global; slot : slot }

(** The index of an element. Any check of it was a statement before. *)
type index =
  | Index_local of local
  | Index_constant of { ty : Integer.t; value : Z.t }

(** A step from a place to another one. *)
type projection =
  | Deref  (** to what the pointer there points to: from `p` to `*p` *)
  | Member of { member : member; slot : slot }
      (** to a member of a struct or a union, or to the payload of a case of an
          enum union: from `s` to `s.x`.

          [slot] is the member's own. What it is in can allow less, as a member
          of a `const` struct is `const`. A bit-field can be laid out as another
          type than that of the slot. *)
  | Tag of Integer.t
      (** from an enum union to the index of the case it holds, of this type:
          `#tag(s)` *)
  | Element of index
      (** from an array to one of its elements, unchecked: `xs[%2]` *)
  | Deref_element of index
      (** to what is that many elements after the one that the pointer there
          points to, unchecked: from `p` to `p[i]`. An element of a slice `a` is
          a [Member] and this: `a.ptr[%2]`. *)

type place = { root : root; projections : projection list }
(** Where the projections lead from the root, the first one first. Finding a
    place cannot fail. There is a picture of one at the top. *)

(** A value made of several others, which are of the type `'part`: operands in a
    function, and other constant values in {!static}. *)
type 'part aggregate =
  | Make_struct of ty * 'part list
      (** a struct or a slice, with a value for each member, in their order:
          [(Point){%1, 2}]. A slice is written [(int[]){.ptr = %3, .len = 2}].
      *)
  | Make_union of { id : Symbol.Body_id.t; member : member; value : 'part }
      (** a union with one member set: [(Number){.f = f}] *)
  | Make_case of {
      id : Symbol.Body_id.t;
      case : member;
      tag : Integer.t;
      payload : 'part;
    }
      (** an enum union that holds the case: [(Shape){.side = n}]. Its tag has
          this type, and the index of the [case] as its value. *)
  | Make_array of { element : ty; values : 'part iarray }
      (** [(int[2]){n, 1}] *)

(** What a module's variable starts as. Nothing computes it, so it is the one
    kind of value that is inside others:

    {v
    type P = struct { int x; int[2] ys; };
    P point = { 1, { 2, 3 } };
    int* second = &point.ys[1];
    v}

    becomes

    {v
    P point = (P){1, (int[2]){2, 3}};       a Make_array in a Make_struct
    int* second = &point.ys[1];             an Address_of
    v} *)
type static =
  | Constant of constant
  | Address_of of {
      root : static_root;
      projections : projection list;
      slot : slot;  (** as in an {!rvalue} *)
    }
      (** of a variable, or of a part of one that is known without running
          anything: `&point.ys[1]` *)
  | Cast of ty * static
      (** to a pointer type, from another one or from an integer *)
  | Aggregate of static aggregate

and static_root =
  | Variable of { global : global; slot : slot }
  | Variable_at of static
      (** a variable, or a part of one, seen as the type that a cast of its
          address points to. If a program casts `&a` to a `B*` and takes the
          address of its member `y`, this is the root of that address. *)

(** A value that is already there. *)
type operand =
  | Constant of constant
  | Load of place
      (** the value there, read where the operand is used. That of a bit-field
          has the member's own type, whatever it is laid out as. *)

(** {1 Steps} *)

(** One step of computing a new value.

    One that has an [at] can fail its check, and then stops the program with the
    message for that position.

    Many have the type of an operand too, although the operand already gives it.
    That is on purpose: [Lower] takes it from the typed tree, so {!Core_check}
    finds an operand that was lowered as another type. *)
type rvalue =
  | Use of operand  (** the operand itself, as the 1 in `n = 1;` *)
  | Address_of of { place : place; slot : slot }
      (** `&p->next`. [slot] is the place as the pointer has it. Its type and
          its access are those at the end of [place]. Its alignment does not
          follow from [place] alone, as it can depend on the size of an element,
          so `Check` works it out, and {!Core_check} does so again. *)
  | Aggregate of operand aggregate
  | Check_bound of {
      kind : bound_kind;
      ty : Integer.t;
      value : operand;
      limit : operand;  (** a `size_t` *)
      at : position;
    }
      (** `#check_index(i, a.len)`: [value], of type [ty], as a `size_t`. One
          that is negative or past the limit is a failed check. *)
  | Cast of ty * operand
      (** `(unsigned char)n`. It cannot fail, and is one of:

          - from a pointer to another pointer type
          - between a pointer and an integer
          - from an integer or a [Bool] to an integer type, keeping the low bits
          - from a number or a [Bool] to the nearest value of a floating type

          A cast from a floating type to an integer is a [Floating_to_integer],
          and one to `bool` is a [Compare] with zero or null. *)
  | In_range of {
      ty : Integer.t;
      value : operand;
      range : Integer.range;
      at : position;
    }
      (** [value], where one outside of [range] is a failed check. It is for
          what is stored in a bit-field. One of 4 bits has the values that
          `#in_range(n, -8, 7)` checks for. *)
  | Floating_to_integer of {
      from : Floating.t;
      into : Integer.t;
      value : operand;
      at : position;
    }
      (** `#truncate(int, x)` for `(int)x`: the value without its fraction. One
          that [into] does not have then is a failed check. *)
  | Assert_present of { ty : ty; pointer : operand; at : position }
      (** `p!`: the pointer, of that type. One that is null is a failed check.
      *)
  | Arith of {
      op : Operator.arith;
      ty : Integer.t;
      lhs : operand;
      rhs : operand;
      at : position;
    }
      (** `a + 1`. Both operands and the result have the type [ty], which is no
          narrower than `int`, except that the count of a shift can have any
          integer type.

          An unsigned type wraps. What C23 leaves undefined for the operator is
          a failed check, such as an overflow of an `int` or a division by zero.
      *)
  | Bit_not of Integer.t * operand  (** `~n` *)
  | Floating_arith of {
      op : Floating.operator;
      ty : Floating.t;
      lhs : operand;
      rhs : operand;
    }
      (** as IEEE 754 has it, which leaves nothing undefined, so there is no
          check. Both operands and the result have the type, to which the result
          is rounded. *)
  | Floating_negate of Floating.t * operand
      (** `-x`, of a zero too, which has a sign. `-n` of an integer is an
          [Arith]: `0 - n`. *)
  | Compare of Operator.compare * operand * operand
      (** `n > 0`, a [Bool]. The operands have one type. *)
  | Not of operand  (** `!b`, of a [Bool] *)

(** {1 Statements} *)

(** Names a loop or a block, for [Break]. Unique in a function. Its text is
    `l2`. *)
type label = Label of int

type stmt = {
  kind : stmt_kind;
  span : Source.Span.t;
      (** the part of the source that it was made from: the innermost expression
          or statement *)
}

(** What control does is made of only a few kinds. There is one loop, and the
    one way out of it is a [Break], which names what it leaves. So this `while`:

    {v
    int first_over(int limit) {
        int n = 1;
        while (n < limit) {
            n *= 2;
        }
        return n;
    }
    v}

    becomes this, with the condition in the loop:

    {v
    int first_over(int limit) {
      int n;                             Declare
      n = 1;                             Assign
      l2: loop {                         Loop
        bool %4 = n < limit;             Declare
        if (%4) {} else { break l2; }    If, with a Break
        n = n * 2;                       Assign
      }
      return n;                          Return
    }
    v}

    A `continue` is a [Break] too, out of a [Labeled] block around the body
    alone, so that the step of a `for` still runs. Here `n` is a parameter and
    `use` a function:

    {v
    for (int i = 0; i < n; i++) {        l4: loop {
                                           bool %6 = i < n;
                                           if (%6) {} else { break l4; }
                                           l5: {
        if (i == 3) continue;                bool %8 = i == 3;
                                             if (%8) { break l5; }
        use(i);                              use(i);
                                           }
                                           i = i + 1;
    }                                    }
    v} *)
and stmt_kind =
  | Declare of local * rvalue option
      (** `int n;` or `int %3 = a + 1;`: a new variable each time it is reached
      *)
  | Assign of place * rvalue
      (** `n = n * 2;`. Neither this nor [Write_volatile] is to a place with
          anything `const` in it, except to a whole local, for its first value.
      *)
  | Read_volatile of local * place
      (** `int %3 = read volatile *at;`: declares the local, with the value
          there.

          This and [Write_volatile] each happen, once and in order, and nothing
          else reads or assigns to a `volatile` place. That is why the read is a
          statement and not a [Load], which has no moment of its own. *)
  | Write_volatile of place * operand  (** `write volatile *at = 1;` *)
  | Call of { result : local option; callee : operand; args : operand list }
      (** `int %4 = f(1);` or `f(1);`. It declares [result], if the value is
          used, which is not a [Void], of which the value is known.

          [callee] is a [Function_pointer], and a constant for a function that
          is called by its name. *)
  | If of { condition : operand; then_ : stmt list; else_ : stmt list }
      (** The condition is a [Bool]. *)
  | Loop of { label : label; body : stmt list }  (** until a [Break] *)
  | Labeled of label * stmt list  (** a block that a [Break] can leave *)
  | Break of label  (** leaves what it names, which is around it *)
  | Switch of {
      value : operand;
      cases : (constant list * label) list;
      default : label;
    }
      (** the [Break] of the case that [value] equals, or of [default]. The
          constants are different.

          It only selects a label. The code of each case comes after a block
          that has its label, so to break out of `l2` is to go to what follows
          it. For a parameter `n`:

          {v
          switch (n) {                 l1: {
              case 1: case 2:            l3: {
                  return 10;               l2: {
              default:                       switch (n) {
                  return 20;                   case 1: case 2: break l2;
          }                                    default: break l3;
                                             }
                                           }
                                           return 10;
                                         }
                                         return 20;
                                       }
          v} *)
  | Fail of { failure : failure; at : position }
      (** `#fail "no case";`: a failed check *)
  | Block of stmt list  (** says how long the variables declared in it last *)
  | Return of operand
      (** `return;` returns the one value of [Void], which is a [Zero]. *)

(** {1 Modules} *)

type fn = {
  symbol : Symbol.t;
  params : local list;
  result : ty;
  body : stmt list;  (** Its end is only reached if [result] is [Void]. *)
  span : Source.Span.t;  (** of its name *)
  closing_brace : Source.Span.t;
  file : Path.t;
      (** that the spans and the positions in it are of, as a failed check names
          it *)
}
(** A function that the module defines. *)

type variable = {
  symbol : Symbol.t;
  slot : slot;
  value : static;
  span : Source.Span.t;
  file : Path.t;  (** that [span] is of *)
}
(** A variable that the module defines. *)

type adt_kind = A_struct | A_union | An_enum_union

type declaration = { id : Symbol.Body_id.t; number : int; adt_kind : adt_kind }
(** A struct, a union or an enum union that has a name here and nothing more.
    The [number] is that of its {!adt}. *)

type adt = {
  id : Symbol.Body_id.t;
  number : int;
      (** 1 for the first struct of its module with this name, 2 for the next
          one, and so on. Those with no name are counted together. It is the
          same in every module that uses the struct. *)
  body : body;
  layout : C_include.layout option;
      (** what C says about a struct of a header. One of Clam has none. *)
}
(** What an [Adt] is. The text of Core lists only the types of the members, as
    [type Point = struct { int; int; };]. *)

and body =
  | Struct of member_decl iarray
  | Union of member_decl iarray
  | Enum_union of { tag : Integer.t; payloads : slot iarray }
      (** laid out as a struct of the tag and an unnamed union of the payloads.
          For [enum union { int side; long area; void none; }]:

          {v
          +-----------+---------------------------+
          | tag: int  |  side: int     if tag = 0 |
          |           |  area: long    if tag = 1 |
          |           |  none: nothing if tag = 2 |
          +-----------+---------------------------+
          v} *)

and member_decl =
  | Whole of slot  (** `int x;` *)
  | Bits of { slot : slot; width : int }  (** a bit-field, `int x : 4;` *)
  | Padding of { ty : ty; width : int }
      (** a bit-field that is no member, `int : 2;`. It still counts for the
          index of the members after it. *)

(** The declaration of a function or a variable, which C needs before its first
    use. *)
type import =
  | Import_function of global * signature
  | Import_variable of global * slot

type t = {
  file : Path.t;  (** the `.clm` of the module *)
  adts : adt Symbol.Body_id.Map.t;
  declared : declaration Symbol.Body_id.Map.t;
      (** what is hidden in another module and only pointers lead to here, as
          after `lib::Total* t = lib::get();`. The text has it as
          [type Total = struct;]. {!Mono} adds these, and none is in [adts] too.
      *)
  imports : import list;
      (** every function and variable the module uses or defines, declared.
          Those of a C header are not here, as the header declares them. *)
  headers : C_include.entity list;  (** what it uses of C headers *)
  variables : variable list;
  functions : fn list;
}
(** One module. *)
