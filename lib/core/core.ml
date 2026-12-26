(** A small typed language with no sugar, between the typed tree and the
    backends. Expressions have no effects, except that evaluating one can fail a
    check. Everything else is a statement, in the order it happens: a read of
    what is `volatile` too. *)

type position = Source.Lines.position

type ty =
  | Integer of Integer.t
  | Floating of Floating.t
  | Bool
  | Void  (** the empty struct, which has one value and no size *)
  | Pointer of ty
      (** may be null; the checker has kept nulls away. One to [Void] is C's
          untyped pointer. *)
  | Function_pointer of signature  (** may be null *)
  | Adt of Symbol.Body_id.t  (** a struct, a union or an enum union *)
  | Abstract of Symbol.t
      (** the type of that name in another module, which does not say what it
          is. Only a pointer to one is a value here. *)
  | Array of { element : ty; length : int }
  | Slice of ty  (** a pointer to the first element, and a [size_t] *)

and signature = { params : ty list; result : ty; is_variadic : bool }

type local = { index : int; name : string option; ty : ty }
(** [index] is unique in a function. [name] is for people, and only what has one
    in the source has it. *)

type global =
  | Native of Symbol.t
  | C_symbol of string
      (** a function or variable of that name in C, declared `extern` *)
  | Header_function of { name : string; params : (ty * string) list }
      (** The types of the parameters are given as C writes them too. *)
  | Header_variable of { name : string; ty : ty }

type member = { index : int; name : string option; is_bit_field : bool }
(** Of a struct, or a case of an enum union, by its place among the members; the
    name is for people. *)

type constant =
  | Integer_value of { ty : Integer.t; value : Z.t }
  | Floating_value of { ty : Floating.t; value : Floating.value }
  | Bool_value of bool
  | Null of ty  (** of this pointer type *)
  | Function of { global : global; signature : signature; ty : ty }
      (** a pointer to it, of the type [ty], which a cast can have changed *)
  | Address of address
  | Text of { element : Integer.t; units : int list; ty : ty }
      (** a pointer to the first of these units, which last as long as the
          program and have a zero after them. [ty] is as for [Function]. *)
  | Struct_value of constant list
  | Union_value of { member : member; value : constant }
  | Case_value of { case : member; tag : Integer.t; payload : constant }
  | Array_value of constant list
  | Zero_value  (** an array, a struct, a union or [Void] *)
  | Slice_value of { element : ty; elements : elements; length : int }

and address = { global : global; path : step list }
(** The outermost step first. *)

and step =
  | To_member of member
  | To_element of int
  | As of ty  (** the same place, through a pointer that was cast to this *)

and elements =
  | Unnamed of constant list  (** an array of their own *)
  | Starting_at of address
  | Text_units of int list  (** as in [Text] *)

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

(** An expression or a place has its type in it where its parts do not give one.
    {!Core_type} works out the others. *)
type expr =
  | Constant of constant
      (** One that is an address, a slice, an array, a struct or a union is only
          in the value of a variable, whose type it has. *)
  | Load of place
      (** the value there. That of a bit-field has the member's own type,
          whatever it is laid out as. *)
  | Address_of of place
  | Member_of of { value : expr; member : member; ty : ty }
  | Make_struct of Symbol.Body_id.t * expr list  (** a value for each member *)
  | Make_union of { id : Symbol.Body_id.t; member : member; value : expr }
  | Make_case of {
      id : Symbol.Body_id.t;
      case : member;
      tag : Integer.t;
      payload : expr;
    }  (** an enum union that holds the case. Its tag has this type. *)
  | Make_array of { element : ty; values : expr list }
  | Zero of ty  (** an array, a struct, a union or [Void] *)
  | Make_slice of { element : ty; pointer : expr; length : expr }
  | Pointer_to_nothing of ty
      (** what an empty slice starts at: not null, and never read *)
  | Slice_pointer of expr
  | Slice_length of expr
  | Check_position of {
      kind : position_kind;
      ty : Integer.t;
      value : expr;
      limit : expr;  (** a [size_t] *)
      at : position;
    }
      (** [value], of type [ty], as a [size_t]. One that is negative or past the
          limit is a failed check. *)
  | Cast of ty * expr
      (** from a pointer to another pointer type, between a pointer and an
          integer, from an integer or a [Bool] to an integer type, keeping the
          low bits, or from a number or a [Bool] to the nearest value of a
          floating type *)
  | In_range of {
      ty : Integer.t;
      value : expr;
      range : Integer.range;
      at : position;
    }  (** One outside of it is a failed check. *)
  | Floating_to_integer of {
      from : Floating.t;
      into : Integer.t;
      value : expr;
      at : position;
    }
      (** without its fraction. One that [into] does not have then is a failed
          check. *)
  | Assert_present of { ty : ty; pointer : expr; at : position }
      (** a pointer of that type. One that is null is a failed check. *)
  | Arith of {
      op : Operator.arith;
      ty : Integer.t;
      lhs : expr;
      rhs : expr;
      at : position;
    }
      (** Both operands and the result have the type, which is no narrower than
          `int`, except that the count of a shift can have any integer type. One
          that is unsigned wraps. What C23 leaves undefined for the operator is
          a failed check. *)
  | Bit_not of Integer.t * expr
  | Floating_arith of {
      op : Floating.operator;
      ty : Floating.t;
      lhs : expr;
      rhs : expr;
    }
      (** as IEEE 754 has it, which leaves nothing undefined: both operands and
          the result have the type, to which the result is rounded *)
  | Floating_negate of expr  (** of a zero too, which has a sign *)
  | Compare of Operator.compare * expr * expr
  | Not of expr  (** of a [Bool] *)
  | Select of { condition : expr; then_ : expr; else_ : expr }
      (** evaluates only the one it selects *)

and place =
  | Local of local
  | Global of { global : global; ty : ty }  (** a variable *)
  | Deref of expr
  | Member of { place : place; member : member; ty : ty }
      (** [ty] is the member's own type. A bit-field can be laid out as another
          one. *)
  | Tag of { place : place; ty : Integer.t }
      (** of an enum union: the index of the case it holds *)
  | Payload of { place : place; member : member; ty : ty }
      (** of the case that an enum union holds *)
  | Element of place * expr  (** of an array, unchecked *)
  | Pointed_element of expr * expr
      (** what is that many elements after the one pointed to, unchecked *)

type callee =
  | Direct of global
  | Through of expr  (** a [Function_pointer] *)
  | Header_expression of { text : string; gives : gives }
      (** what a macro stands for, which takes nothing *)

and gives = Pointer_to_place | Value

(** Names a loop or a block, for [Break]. Unique in a function. *)
type label = Label of int

type stmt =
  | Declare of local * expr option
      (** a new variable each time it is reached *)
  | Assign of place * expr
  | Read_volatile of local * place
      (** declares the local, with the value there. This and [Write_volatile]
          each happen, once and in order. *)
  | Write_volatile of place * expr  (** as [Assign] *)
  | Call of { result : local option; callee : callee; args : expr list }
      (** declares [result], if the value is used. It is not a [Void], of which
          the value is known. *)
  | Discard of expr
  | If of { condition : expr; then_ : stmt list; else_ : stmt list }
  | Loop of { label : label; body : stmt list }  (** until a [Break] *)
  | Labeled of label * stmt list  (** a block that a [Break] can leave *)
  | Break of label  (** leaves what it names, which is around it *)
  | Switch of {
      value : expr;
      cases : (constant list * label) list;
      default : label;
    }
      (** the [Break] of the case that [value] equals, or of [default]. The
          constants are different. *)
  | Fail of { failure : failure; at : position }  (** a failed check *)
  | Block of stmt list
  | Return of expr

type fn = {
  symbol : Symbol.t;
  params : local list;
  result : ty;
  body : stmt list;  (** Its end is only reached if [result] is [Void]. *)
}

type variable = { symbol : Symbol.t; ty : ty; value : constant }

type adt = {
  id : Symbol.Body_id.t;
  body : body;
  packing : int option;  (** the most bytes that a member is aligned to *)
}

and body =
  | Struct of field list
  | Union of field list
  | Enum_union of { tag : Integer.t; payloads : ty list }
      (** laid out as a struct of the tag and an unnamed union of the payloads
      *)

and field =
  | Whole of ty
  | Bits of { ty : ty; width : int }
  | Padding of { ty : ty; width : int }  (** a bit-field that is no member *)

type import =
  | Import_function of global * signature
  | Import_variable of global * ty
  | Import_header of ty list
      (** the types of something from a C header, which C has declared *)

type t = {
  file : Path.t;  (** that the positions are in, as a failed check names it *)
  adts : adt Symbol.Body_id.Map.t;
  imports : import list;
      (** every function and variable the module uses or defines, declared *)
  headers : C_include.entity list;  (** what it uses of C headers *)
  variables : variable list;
  functions : fn list;
}
