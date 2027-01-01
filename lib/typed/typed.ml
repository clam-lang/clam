(** A module after checking: every name is a symbol, every expression has a type
    and every literal has a value. [Check] makes one, and [Lower] turns it into
    Core.

    It is still a tree with the shape of the program, but it says what the
    program leaves out: each conversion is a node, a condition is known from a
    value, and an index says whether it is checked.

    {v
    long add(long total, int[] xs, int i) {
        return total + xs[i];
    }

    Return
      Arith Add : long
        |-- lhs   Load (Variable total) : long
        +-- rhs   Convert : long                not in the program
                    Load : int
                      Element
                        |-- base    In_slice
                        |             Load (Variable xs) : int[]
                        +-- index   Load (Variable i) : int
    v}

    A place, such as `xs[i]`, says where something is, and a [Load] around it
    reads it. On the left of an `=` and under an `&` there is only the place.

    If the module has an error, what is wrong is left out of the tree or is an
    [Invalid]. Such a tree is only for finding more errors. *)

module Span = Source.Span

type direction = Up | Down

(** Which value `++` or `--` gives: `x++` the one before, `++x` the one after.
*)
type step_value = Before | After

type member = {
  index : int;
  name : string option;
  is_bit_field : bool;
  range : Integer.range option;
      (** the values that a bit-field has, if they are not all of its type's.
          For `unsigned level : 3;` they are 0 to 7. *)
  is_unaligned : bool;  (** as in {!Ty.member} *)
}
(** A member of a struct or a union, or a case of an enum union. [index] is its
    place among all the members, from 0, and says which it is. The name is only
    for people, and an anonymous member has none. *)

type expr = {
  kind : expr_kind;
  ty : Ty.t;
  span : Span.t;  (** of a conversion that is not written, that of the value *)
}

and expr_kind =
  | Int of Z.t
      (** `3`, an enumerator, or what is known when compiling. The type is that
          of the [expr], and it has the value. *)
  | Floating of Floating.value  (** `2.5`, as for [Int] *)
  | Bool of bool
  | Null  (** `nullptr` *)
  | Text of int iarray
      (** a string literal, by its units: a slice of them, or a pointer to them
          with a zero after them, by the type of the whole *)
  | Function of Symbol.t  (** the name of a function: a pointer to it *)
  | Load of accessed  (** the value that a place has, as `x` or `xs[i]` *)
  | Address_of of place  (** `&x` *)
  | Member_of of { value : expr; member : member }
      (** `origin().x`: a member of a struct or a union that is not in a place.
          For one that is, there is a [Load] of a [Member]. *)
  | Members of { values : expr list; layout : layout }
      (** a struct, a union or an array from a braced list. [values] are in the
          order of evaluation, which is the one they are written in, and
          [layout] says where each goes. *)
  | Case_of of { case : member; payload : expr option }
      (** an enum union that holds this case. One that is [Void] has no payload.
      *)
  | Coerce of expr
      (** The same value, seen as the type of the [expr]: an `int*` as a `const
          int*`, an `int*?` or a `void*`. Nothing is computed, unlike in a
          [Convert]. *)
  | Convert of { value : expr; at : Span.t }
      (** C's cast to the type of the [expr], written or not. [at] is what a
          check that fails points at.

          {v
          to an integer type    from an integer: the low bits
                                from a floating type: without the fraction,
                                checked to fit
                                from a pointer: its address
          to an optional        from an integer: the pointer with that address
          to a floating type    the nearest value
          to bool               whether it is not zero or null
          to void               nothing: the value is dropped
          v} *)
  | In_range of { value : expr; range : Integer.range; at : Span.t }
      (** what is stored in a bit-field, checked to be a value it has. In
          `f.level = n;` it is around the `n`. *)
  | To_enum of { value : expr; enumerators : Ty.enumerator list; at : Span.t }
      (** `#to_enum(Color, n)`: an integer as the enum that is the type of the
          [expr], checked to be the value of one of these *)
  | Zeroes
      (** an array, a struct or a union whose parts are all zero, from a braced
          list with nothing in it *)
  | Slice_literal of { values : expr list; elements : layout iarray }
      (** a braced list where a slice is expected: a slice of an unnamed array
          of these elements. [values] are in the order of evaluation, as for
          [Members]. *)
  | Element_of of { array : expr; index : expr; at : Span.t }
      (** `three()[i]`: an element of an array that is not in a place. [at] is
          what the check of the index points at. *)
  | Part of {
      base : sequence;
      low : expr option;
      high : expr option;
      at : Span.t;
    }
      (** a slice: `xs[low..high]`. With neither bound it is all of an array, as
          where an `int[4]` is given for an `int[]`. *)
  | Length_of of expr  (** `xs.len`, of a slice *)
  | Pointer_of of expr  (** `xs.ptr`, of a slice: to its first element *)
  | Call of { callee : expr; args : expr list }
      (** [callee] is a pointer to a function. *)
  | Negate of { operand : expr; at : Span.t }  (** `-n` *)
  | Bit_not of expr  (** `~n` *)
  | Not of expr
      (** `!p`. The operand is a condition: a number, a pointer or a `bool`. So
          are the operands of [Logical_and] and [Logical_or]. *)
  | Arith of { op : Operator.arith; lhs : expr; rhs : expr; at : Span.t }
      (** The operands have the type of the whole, except that the count of a
          shift has an integer type of its own. *)
  | Compare of { op : Operator.compare; lhs : expr; rhs : expr }
      (** This, [Not], [Logical_and] and [Logical_or] are of type [Bool]. Where
          C has an `int`, as in `int n = a && b;`, there is a [Convert] around
          them. *)
  | Logical_and of expr * expr
  | Logical_or of expr * expr
  | Conditional of { condition : expr; then_ : expr; else_ : expr }
      (** `c ? a : b` *)
  | Assert_present of { pointer : expr; at : Span.t }
      (** `p!`: an optional, checked not to be null *)
  | Null_coalesce of { value : expr; default : expr }
      (** `p ?? q`: [value] is an optional, and [default] has the type of the
          [expr]. It is only evaluated if [value] is null. *)
  | Step of {
      target : accessed;
      direction : direction;
      value : step_value;
      at : Span.t;
    }  (** `x++`, `++x`, `x--` or `--x` *)
  | Invalid  (** what was here has been reported *)

(** Where each of the values of a braced list goes. The values are kept apart,
    in the order they are written, as that is the order they are evaluated in:

    {v
    type Shape = struct {
        int kind;
        union { int side; float radius; };
        int[2] at;
    };
    Shape make(int a, int b) {
        return { .side = a, .at = { b, 0 }, .kind = 1 };
    }

    values    0: a    1: b    2: 0    3: 1

    layout    Struct_of Shape
                |-- Value_at 3               kind
                |-- Union_of side            the anonymous union
                |     +-- Value_at 0
                +-- Array_of int             at
                      |-- Value_at 1
                      +-- Value_at 2
    v} *)
and layout =
  | Value_at of int  (** the place of one among the values *)
  | Struct_of of Ty.Body_id.t * layout list
  | Union_of of Ty.Body_id.t * member * layout
  | Array_of of Ty.t * layout list  (** the type of an element, and each one *)

(** What can be assigned to and pointed to: an lvalue. For a `Node* p`,
    `p.count` is a [Member] of the [Deref] of the [Load] of `p`: Clam has no
    `->`, and here the pointer that is followed is written out. *)
and place =
  | Variable of Symbol.t
  | Deref of expr  (** `*p` *)
  | Member of place * member  (** `s.x` *)
  | Element of { base : sequence; index : expr; at : Span.t }
      (** `xs[i]`. The index is checked, unless [base] is a pointer. *)

and accessed = { place : place; slot : Ty.slot }
(** A place that is read or assigned to, and what it is. A [Volatile] access
    happens exactly as often as it is written, and in order with the others. *)

(** What has elements one after another, and so can be indexed. *)
and sequence =
  | In_array of { place : place; length : int }  (** an `int[4]` in a place *)
  | In_slice of expr  (** an `int[]` *)
  | At_pointer of expr  (** an `int*`, whose length is not known *)

type compound = {
  op : Operator.arith;
  at : Span.t;
  target_ty : Ty.t;
  computed_in : Ty.t;  (** which the target's value converts to and back from *)
}
(** The operator of `+=` and the like. For a `short x`, `x += 1` has the
    [target_ty] `short` and is [computed_in] an `int`. *)

(** Names a loop or a `switch`, unique in a function. Every one has a label,
    also if the program gives it none, and each [Break] and [Continue] says
    which it is for. *)
type label = Label of int

type local = {
  symbol : Symbol.t;
  slot : Ty.slot;
  initializer_ : expr option;
  span : Span.t;
}

type stmt = { kind : stmt_kind; span : Span.t }
(** A statement. A `defer` is none of these: [Check] puts a copy of what is
    deferred at each way out of its block.

    {v
    void done(int n) {
    }
    void f(int n) {
        outer: while (true) {
            defer done(n);
            while (true) {
                if (n == 1) {
                    break outer;
                }
            }
        }
    }

    the arm of the if:   Expr (done(n))       from the defer
                         Break outer
    v} *)

and stmt_kind =
  | Local of local
  | Assign of { target : accessed; compound : compound option; value : expr }
      (** `x = value;`, or `x += value;` if there is a [compound] *)
  | Expr of expr
  | Return of { value : expr option; deferred : stmt list }
      (** [deferred] runs once the value is known, and does not change it: with
          `defer n = 0;` before it, `return n;` gives what `n` was. *)
  | Block of stmt list
  | If of { header : header; then_ : stmt list; else_ : stmt list }
  | While of { label : label; header : header; body : stmt list }
  | Do of { label : label; body : stmt list; condition : expr }
  | For of {
      label : label;
      init : stmt list;
      condition : expr option;
      step : stmt list;
      body : stmt list;
    }
  | Loop of { label : label; body : stmt list }  (** until a [Break] *)
  | Switch of {
      label : label;
      header : header;
      clauses : clause list;
      otherwise : otherwise;
    }
      (** on the header's condition, which is any value here. Where it is an
          enum union the cases are [Case]s. *)
  | Break of label
  | Continue of label
  | Invalid_stmt  (** what was here has been reported *)

and header = { declared : local list; condition : expr }
(** What is in the parentheses of an `if`, a `while` or a `switch`. In `if (int
    n = a; n > 0)` the `n` is [declared]. *)

and clause = { cases : case list; bound : bound option; body : stmt list }
(** The statements that one or more labels share, as `case 1: case 2: f();`. The
    end of [body] leads to the next clause, as in C. *)

(** A label of a `switch`: `case 3:`, `case .side(n):` on an enum union, or
    `default:`. *)
and case = Value of constant | Case of member | Default

and bound = { symbol : Symbol.t; case : member; ty : Ty.t; by : by }
(** A variable of a clause with one label, for what the case holds. *)

(** What the variable of a [bound] holds. *)
and by =
  | Copy  (** `case .side(n):`, a copy of the payload *)
  | Pointer_to
      (** `case .side( *n):`, a pointer to the payload in the place that is
          switched on *)

(** What a [Switch] with no [Default] does with a value it has no case for. *)
and otherwise =
  | Nothing  (** goes on after the `switch` *)
  | Impossible of Span.t
      (** it has a case for all that the type has, so another value is a failed
          check *)

(** A value that is known when compiling, which [Check.Constant.eval] finds for
    a typed expression: what a module's variable starts as, the value of a
    `case`, or that of the initializer of a `constexpr` constant.

    {v
    type Point = struct { int x; int y; };
    Point origin = { 0, 0 };     Struct_value [Int_value 0; Int_value 0]
    int* y = &origin.y;          Address { origin, [To_member y] }
    constexpr long LIMIT = 64;   Int_value { long, 64 }
    v}

    Unlike an [Interface.constant], it can be an address or an aggregate, and it
    stays inside one module. It has no enum: a value of an enum is an
    [Int_value] of the enum's integer type. [constant_of_value] in
    [Constant_expression] makes an [Interface.constant] of a `constexpr` one,
    and `lib/lower/constant.ml` makes a [Core.static] of a variable's, and a
    [Core.constant] of a case's. *)
and constant =
  | Int_value of { ty : Integer.t; value : Z.t }
  | Floating_value of { ty : Floating.t; value : Floating.value }
  | Bool_value of bool
  | Null_value of Ty.t  (** of this type *)
  | Function_address of { symbol : Symbol.t; ty : Ty.t }
      (** [ty] is that of the pointer, which a cast can have changed. *)
  | Address of address
  | Text_value of { element : Integer.t; units : int iarray; ty : Ty.t }
      (** a pointer to the units, which have a zero after them. [ty] is as for
          [Function_address]. *)
  | Array_value of constant list
  | Zero_value  (** an array, a struct or a union *)
  | Slice_value of { element : Ty.slot; elements : elements; length : int }
  | Struct_value of constant list
  | Union_value of { member : member; value : constant }
  | Case_value of {
      union : Ty.Body_id.t;
      case : member;
      payload : constant option;
    }

and address = { variable : Symbol.t; path : step list }
(** Of a module's variable, or of what the path leads to inside it, the
    outermost step first.

    {v
    type A = struct { char a; char b; int c; };
    type B = struct { int x; int y; };
    A a = { 1, 2, 3 };
    int[3] xs = { 1, 2, 3 };

    int* plain = &a.c;                variable a,  path [To_member c]
    int* second = &xs[1];             variable xs, path [To_element 1]
    int* member = &((B* )(&a)).y;     variable a,  path [As B; To_member y]
    v} *)

(** One step of the path of an [address]. *)
and step =
  | To_member of member
  | To_element of int
  | As of Ty.slot
      (** the same place, through a pointer that was cast to one to this *)

(** What a slice points to.

    {v
    int[] all = { 4, 5 };             Unnamed [|4; 5|]
    int[] some = xs[1..];             Starting_at &xs[1]
    const char[] text = "hi";         Text_units [|104; 105|]
    v} *)
and elements =
  | Unnamed of constant iarray  (** an array of their own *)
  | Starting_at of address  (** of the first *)
  | Text_units of int iarray  (** those of a string literal *)

type param = { symbol : Symbol.t option; slot : Ty.slot }
(** [symbol] is [None] for a parameter with no name. *)

type fn = {
  symbol : Symbol.t;
  params : param list;
  result : Ty.t;
  body : stmt list;
  span : Span.t;  (** of its name *)
  closing_brace : Span.t;
}

type variable = { symbol : Symbol.t; value : constant; span : Span.t }

type functor_ = {
  functor_id : Symbol.Application.functor_;
  functions : fn list;
  variables : variable list;
}
(** What the body of a functor defines. *)

type t = {
  module_id : Symbol.Module_id.t;
  next_index : int;  (** the first that no symbol of the module has *)
  functions : fn list;
  variables : variable list;
  functors : functor_ list;
      (** What they define is not in [functions] and [variables]. There is only
          code for it where a functor is applied. *)
  structs : Ty.structs;
      (** every struct, union and enum union a type here can name *)
  locals : Ty.slot Symbol.Map.t;
      (** the type of each parameter and variable of [functions] and of the
          functions of [functors], and of each name that a `case` binds, for an
          editor. It is the map that the check keeps as it goes. *)
  constants : Interface.constant Symbol.Map.t;
      (** the value of each enumerator and `constexpr` constant that these
          functions declare, for an editor. In the functions, a use of one is
          its value. *)
  names : Named.name list;
      (** what each name of a member or a case in a function stands for, and
          where the members of the bodies in functions are declared, for an
          editor *)
}
