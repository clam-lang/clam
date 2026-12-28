(** A small typed language with no sugar, between the typed tree and the
    backends. It is flat: a statement does one thing, with values that are
    already there. An {!operand} is such a value, and an {!rvalue} makes a new
    one from operands. Only an [rvalue] can fail a check, and a statement has at
    most one, so the statements say in which order everything happens. *)

type position = Source.Lines.position

type ty =
  | Integer of Integer.t
  | Floating of Floating.t
  | Bool
  | Void  (** the empty struct, which has one value and no size *)
  | Pointer of pointer
      (** may be null; the checker has kept nulls away. One to [Void] is C's
          untyped pointer. *)
  | Function_pointer of signature  (** may be null *)
  | Adt of Symbol.Body_id.t  (** a struct, a union or an enum union *)
  | Abstract of Symbol.t
      (** the type of that name in another module, which does not say what it
          is. Only a pointer to one is a value here. *)
  | Array of { element : ty; length : int }
      (** Its elements have the access of the slot that it is in. *)
  | Slice of slice
      (** a struct of a pointer to the first element and a [size_t]. It has no
          declaration, as it is the same type in every module. *)

and pointer = {
  pointee : ty;
  access : Qualifier.access;  (** to what it points to, through it *)
  aliasing : Qualifier.aliasing;
}

and slice = { element : ty; access : Qualifier.access }

and slot = { ty : ty; access : Qualifier.access }
(** A place: a variable, a member or an element. What it holds, and the access
    to the place itself. The value there has the type without a `restrict` of
    its own, as a copy of what is `restrict` is not. *)

and signature = { params : ty list; result : ty; is_variadic : bool }

type local = { index : int; kind : local_kind; slot : slot }
(** [index] is unique in a function. Only a parameter can be `const`: another
    local can get its first value from an [Assign], and `Check` has seen to it
    that the program has no other to what is `const`. *)

and local_kind =
  | Variable of string option
      (** Something can point to it, and it can be written at any time. The name
          is for people: a parameter can have none, and the array of a slice
          literal has none. *)
  | Temporary
      (** gets its value once each time it is declared, before it is read, and
          nothing points to it *)

type global =
  | Native of Symbol.t
  | C_symbol of string
      (** a function or variable of that name in C, declared `extern` *)
  | Header_function of { name : string; param_types_in_c : string list }
      (** with the types of its parameters as C writes them *)
  | Header_variable of { name : string; slot : slot }
      (** or a macro that stands for a place, as `errno` *)
  | Header_macro of string
      (** a macro that stands for a value. It can only be called, with no
          arguments, which evaluates it. *)

type member = { index : int; name : string option; is_bit_field : bool }
(** Of a struct, or a case of an enum union, by its place among the members; the
    name is for people. *)

type constant =
  | Integer_value of { ty : Integer.t; value : Z.t }
  | Floating_value of { ty : Floating.t; value : Floating.value }
  | Bool_value of bool
  | Null of ty  (** of this pointer type *)
  | Function of { global : global; signature : signature }
      (** a pointer to it *)
  | Text of { element : Integer.t; units : int list }
      (** a pointer to the first of these units, which last as long as the
          program and have a zero after them *)
  | Zero of ty  (** an array, a struct, a union or [Void] *)
  | Align_of of ty  (** a [size_t] *)

(** What a checked position must not be greater than, or for an [Index] not even
    equal to. *)
type position_kind =
  | Index
  | Slice_end  (** against the length *)
  | Slice_start  (** against the end of the slice *)

(** Why a [Fail] is reached. *)
type failure =
  | No_enumerator  (** has the operand of a [#to_enum] as its value *)
  | No_case  (** is for the value of a [switch] on an enum or an enum union *)

(** A place has its type in it where its parts do not give one, and so has an
    [rvalue]. {!Core_type} works out the others. *)

type root = Local of local | Global of { global : global; slot : slot }

type index =
  | Index_local of local
  | Index_constant of { ty : Integer.t; value : Z.t }

(** A step from a place to another one. *)
type projection =
  | Deref  (** to what the pointer there points to *)
  | Member of { member : member; slot : slot }
      (** of a struct or a union, or the payload of a case of an enum union.
          [slot] is the member's own. What it is in can allow less, and a
          bit-field can be laid out as another type. *)
  | Tag of Integer.t
      (** of an enum union: the index of the case it holds, of this type *)
  | Element of index  (** of an array, unchecked *)
  | Deref_element of index
      (** what is that many elements after the one that the pointer there points
          to, unchecked *)

type place = { root : root; projections : projection list }
(** Where the projections lead from the root, the first one first. Finding a
    place cannot fail. *)

(** A value made of several others. *)
type 'part aggregate =
  | Make_struct of ty * 'part list
      (** a struct or a slice, with a value for each member *)
  | Make_union of { id : Symbol.Body_id.t; member : member; value : 'part }
  | Make_case of {
      id : Symbol.Body_id.t;
      case : member;
      tag : Integer.t;
      payload : 'part;
    }  (** an enum union that holds the case. Its tag has this type. *)
  | Make_array of { element : ty; values : 'part list }

(** What a module's variable starts as. Nothing computes it, so it is the one
    kind of value that is inside others. *)
type static =
  | Constant of constant
  | Address_of of { root : static_root; projections : projection list }
      (** of a variable, or of a part of one that is known without running
          anything *)
  | Cast of ty * static
      (** to a pointer type, from another one or from an integer *)
  | Aggregate of static aggregate

and static_root =
  | Variable of { global : global; slot : slot }
  | Variable_at of static
      (** a variable, or a part of one, seen as the type that a cast of its
          address points to *)

(** A value that is already there. *)
type operand =
  | Constant of constant
  | Load of place
      (** the value there. That of a bit-field has the member's own type,
          whatever it is laid out as. *)

(** One step of computing a new value. Many have the type of an operand too.
    That is on purpose: `Lower` takes it from the typed tree, so {!Core_check}
    finds an operand that was lowered as another type. *)
type rvalue =
  | Use of operand
  | Address_of of place
  | Aggregate of operand aggregate
  | Check_position of {
      kind : position_kind;
      ty : Integer.t;
      value : operand;
      limit : operand;  (** a [size_t] *)
      at : position;
    }
      (** [value], of type [ty], as a [size_t]. One that is negative or past the
          limit is a failed check. *)
  | Cast of ty * operand
      (** from a pointer to another pointer type, between a pointer and an
          integer, from an integer or a [Bool] to an integer type, keeping the
          low bits, or from a number or a [Bool] to the nearest value of a
          floating type *)
  | In_range of {
      ty : Integer.t;
      value : operand;
      range : Integer.range;
      at : position;
    }  (** One outside of it is a failed check. *)
  | Floating_to_integer of {
      from : Floating.t;
      into : Integer.t;
      value : operand;
      at : position;
    }
      (** without its fraction. One that [into] does not have then is a failed
          check. *)
  | Assert_present of { ty : ty; pointer : operand; at : position }
      (** a pointer of that type. One that is null is a failed check. *)
  | Arith of {
      op : Operator.arith;
      ty : Integer.t;
      lhs : operand;
      rhs : operand;
      at : position;
    }
      (** Both operands and the result have the type, which is no narrower than
          `int`, except that the count of a shift can have any integer type. One
          that is unsigned wraps. What C23 leaves undefined for the operator is
          a failed check. *)
  | Bit_not of Integer.t * operand
  | Floating_arith of {
      op : Floating.operator;
      ty : Floating.t;
      lhs : operand;
      rhs : operand;
    }
      (** as IEEE 754 has it, which leaves nothing undefined: both operands and
          the result have the type, to which the result is rounded *)
  | Floating_negate of Floating.t * operand
      (** of a zero too, which has a sign *)
  | Compare of Operator.compare * operand * operand
  | Not of operand  (** of a [Bool] *)

(** Names a loop or a block, for [Break]. Unique in a function. *)
type label = Label of int

type stmt = { kind : stmt_kind; span : Source.Span.t }
(** [span] is the part of the source that it was made from: the innermost
    expression or statement. *)

and stmt_kind =
  | Declare of local * rvalue option
      (** a new variable each time it is reached *)
  | Assign of place * rvalue
      (** Neither this nor [Write_volatile] is to a place with anything `const`
          in it, except to a whole local, for its first value. *)
  | Read_volatile of local * place
      (** declares the local, with the value there. This and [Write_volatile]
          each happen, once and in order, and nothing else reads or assigns to a
          `volatile` place. *)
  | Write_volatile of place * operand
  | Call of { result : local option; callee : operand; args : operand list }
      (** declares [result], if the value is used. It is not a [Void], of which
          the value is known. [callee] is a [Function_pointer], and a constant
          for a function that is called by its name. *)
  | If of { condition : operand; then_ : stmt list; else_ : stmt list }
  | Loop of { label : label; body : stmt list }  (** until a [Break] *)
  | Labeled of label * stmt list  (** a block that a [Break] can leave *)
  | Break of label  (** leaves what it names, which is around it *)
  | Switch of {
      value : operand;
      cases : (constant list * label) list;
      default : label;
    }
      (** the [Break] of the case that [value] equals, or of [default]. The
          constants are different. *)
  | Fail of { failure : failure; at : position }  (** a failed check *)
  | Block of stmt list
  | Return of operand

type fn = {
  symbol : Symbol.t;
  params : local list;
  result : ty;
  body : stmt list;  (** Its end is only reached if [result] is [Void]. *)
  span : Source.Span.t;  (** of its name *)
  closing_brace : Source.Span.t;
}

type variable = {
  symbol : Symbol.t;
  slot : slot;
  value : static;
  span : Source.Span.t;
}

type adt = {
  id : Symbol.Body_id.t;
  body : body;
  packing : int option;  (** the most bytes that a member is aligned to *)
}

and body =
  | Struct of member_decl list
  | Union of member_decl list
  | Enum_union of { tag : Integer.t; payloads : slot list }
      (** laid out as a struct of the tag and an unnamed union of the payloads
      *)

and member_decl =
  | Whole of slot
  | Bits of { slot : slot; width : int }
  | Padding of { ty : ty; width : int }  (** a bit-field that is no member *)

type import =
  | Import_function of global * signature
  | Import_variable of global * slot

type t = {
  file : Path.t;  (** that the positions are in, as a failed check names it *)
  adts : adt Symbol.Body_id.Map.t;
  imports : import list;
      (** every function and variable the module uses or defines, declared.
          Those of a C header are not here, as the header declares them. *)
  headers : C_include.entity list;  (** what it uses of C headers *)
  variables : variable list;
  functions : fn list;
}
