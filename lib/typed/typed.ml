(** A module after checking: every name is a symbol, every expression has a type
    and every literal has a value. *)

module Span = Source.Span

type direction = Up | Down

(** Which value [++] or [--] gives: [x++] the one before, [++x] the one after.
*)
type step_value = Before | After

type member = {
  index : int;
  name : string option;
  is_bit_field : bool;
  range : Integer.range option;
      (** the values that a bit-field has, if they are not all of its type's *)
  is_unaligned : bool;  (** as in {!Ty.member} *)
}
(** Of a struct, by its place among the members. *)

type expr = {
  kind : expr_kind;
  ty : Ty.t;
  span : Span.t;  (** of a conversion that is not written, that of the value *)
}

and expr_kind =
  | Int of Z.t  (** of the type of the whole, which has the value *)
  | Floating of Floating.value
      (** of the type of the whole, which has the value *)
  | Bool of bool
  | Null
  | Text of int list
      (** a string literal, by its units: a slice of them, or a pointer to them
          with a zero after them, by the type of the whole *)
  | Function of Symbol.t  (** a pointer to it *)
  | Load of accessed  (** the value a place has *)
  | Address_of of place
  | Member_of of { value : expr; member : member }
      (** of a struct or a union that is not in a place *)
  | Members of { values : expr list; layout : layout }
      (** a struct, a union or an array, and its values in the order of
          evaluation *)
  | Case_of of { case : member; payload : expr option }
      (** an enum union that holds this case. One that is [Void] has no payload.
      *)
  | Coerce of expr  (** to the type of the whole *)
  | Convert of { value : expr; at : Span.t }
      (** as C's cast to the type of the whole. An integer type keeps the low
          bits of an integer, and drops the fraction of a floating number, which
          is checked to fit. A floating type has the nearest value, and `bool`
          is whether there is one other than zero. To `void`, the value is
          dropped. *)
  | In_range of { value : expr; range : Integer.range; at : Span.t }
      (** what is stored in a bit-field, checked to be a value it has *)
  | To_enum of { value : expr; enumerators : Ty.enumerator list; at : Span.t }
      (** an integer to the enum of the whole, checked to be the value of one of
          these *)
  | Zeroes  (** an array, a struct or a union *)
  | Slice_literal of { values : expr list; elements : layout list }
      (** a slice of an unnamed array of these elements, and their values in the
          order of evaluation *)
  | Element_of of { array : expr; index : expr; at : Span.t }
      (** of an array that is not in a place *)
  | Part of {
      base : sequence;
      low : expr option;
      high : expr option;
      at : Span.t;
    }  (** a slice: [xs[low..high]] *)
  | Length_of of expr  (** of a slice *)
  | Pointer_of of expr  (** of a slice, to its first element *)
  | Call of { callee : expr; args : expr list }
      (** [callee] is a pointer to a function. *)
  | Negate of { operand : expr; at : Span.t }
  | Bit_not of expr
  | Not of expr
      (** of a condition, as the operands of [Logical_and] and [Logical_or] are
      *)
  | Arith of { op : Operator.arith; lhs : expr; rhs : expr; at : Span.t }
      (** The operands have the type of the whole, except that the count of a
          shift has an integer type of its own. *)
  | Compare of { op : Operator.compare; lhs : expr; rhs : expr }
      (** This, [Not], [Logical_and] and [Logical_or] are of type [Bool], and
          are converted to C's `int` where they are not conditions. *)
  | Logical_and of expr * expr
  | Logical_or of expr * expr
  | Conditional of { condition : expr; then_ : expr; else_ : expr }
  | Assert_present of { pointer : expr; at : Span.t }
      (** [p!], of an optional *)
  | Null_coalesce of { value : expr; default : expr }
      (** [p ?? q]: [value] is an optional, and [default] has the type of the
          whole *)
  | Step of {
      target : accessed;
      direction : direction;
      value : step_value;
      at : Span.t;
    }
  | Invalid  (** what was here has been reported *)

(** Where each value goes, which can be in an anonymous member. *)
and layout =
  | Value_at of int  (** the place of one among the values *)
  | Struct_of of Ty.Body_id.t * layout list
  | Union_of of Ty.Body_id.t * member * layout
  | Array_of of Ty.t * layout list  (** the type of an element, and each one *)

(** What can be assigned to and pointed to: an lvalue. *)
and place =
  | Variable of Symbol.t
  | Deref of expr
  | Member of place * member
  | Element of { base : sequence; index : expr; at : Span.t }
      (** checked, unless [base] is a pointer *)

and accessed = { place : place; slot : Ty.slot }
(** A place that is read or assigned to, and what it is. A [Volatile] access
    happens exactly as often as it is written, and in order with the others. *)

(** What has elements one after another. *)
and sequence =
  | In_array of { place : place; length : int }
  | In_slice of expr
  | At_pointer of expr

type compound = {
  op : Operator.arith;
  at : Span.t;
  target_ty : Ty.t;
  computed_in : Ty.t;  (** which the target's value converts to and back from *)
}
(** The operator of [+=] and the like. *)

(** Names a loop or a `switch`, unique in a function. *)
type label = Label of int

type local = {
  symbol : Symbol.t;
  slot : Ty.slot;
  initializer_ : expr option;
  span : Span.t;
}

type stmt = { kind : stmt_kind; span : Span.t }

and stmt_kind =
  | Local of local
  | Assign of { target : accessed; compound : compound option; value : expr }
  | Expr of expr
  | Return of { value : expr option; deferred : stmt list }
      (** [deferred] runs once the value is known, and does not change it. *)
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

and clause = { cases : case list; bound : bound option; body : stmt list }
(** The statements that one or more labels share. The end of [body] leads to the
    next clause, as in C. *)

and case = Value of constant | Case of member | Default

and bound = { symbol : Symbol.t; case : member; ty : Ty.t; by : by }
(** A variable of a clause with one label, for what the case holds. *)

and by =
  | Copy
  | Pointer_to  (** the payload in the place that is switched on *)

(** What a [Switch] with no [Default] does with a value it has no case for. *)
and otherwise =
  | Nothing
  | Impossible of Span.t
      (** it has a case for all that the type has, so another value is a failed
          check *)

and constant =
  | Int_value of { ty : Integer.t; value : Z.t }
  | Floating_value of { ty : Floating.t; value : Floating.value }
  | Bool_value of bool
  | Null_value of Ty.t  (** of this type *)
  | Function_address of { symbol : Symbol.t; ty : Ty.t }
      (** [ty] is that of the pointer, which a cast can have changed. *)
  | Address of address
  | Text_value of { element : Integer.t; units : int list; ty : Ty.t }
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
    outermost step first. *)

and step =
  | To_member of member
  | To_element of int
  | As of Ty.slot
      (** the same place, through a pointer that was cast to one to this *)

and elements =
  | Unnamed of constant list  (** an array of their own *)
  | Starting_at of address  (** of the first *)
  | Text_units of int list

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

type t = {
  module_id : Symbol.Module_id.t;
  next_index : int;  (** the first that no symbol of the module has *)
  functions : fn list;
  variables : variable list;
  structs : Ty.structs;  (** every struct and enum union a type here can name *)
}
