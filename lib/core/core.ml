(** A small typed language with no sugar, between the typed tree and the
    backends. Expressions have no effects, except that evaluating one can fail a
    check. Everything else is a statement, in the order it happens. *)

type position = Source.Lines.position

type ty =
  | Integer of Integer.t
  | Bool
  | Pointer of ty  (** may be null; the checker has kept nulls away *)
  | Void_pointer
  | Struct of Symbol.Struct_id.t

type local = { index : int; name : string; ty : ty }
(** [index] is unique in a function; [name] is for people. *)

type global =
  | Native of Symbol.t
  | C_symbol of string  (** a function or variable of that name in C *)

type member = { index : int; name : string }
(** Of a struct, by its place among the members; the name is for people. *)

type constant =
  | Integer_value of { ty : Integer.t; value : Z.t }
  | Bool_value of bool
  | Null
  | Address of { global : global; members : member list }
      (** the outermost member first *)
  | Struct_value of constant list

type expr =
  | Constant of constant
  | Load of place  (** the value there *)
  | Address_of of place
  | Member_of of expr * member
  | Make_struct of Symbol.Struct_id.t * expr list
      (** a value for each member *)
  | Cast of ty * expr
      (** from a pointer to another pointer type, or from an integer or a [Bool]
          to an integer type, keeping the low bits *)
  | Narrow of {
      from : Integer.t;
      into : Integer.t;
      value : expr;
      at : position;
    }  (** One that [into] does not have is a failed check. *)
  | Assert_present of { ty : ty; pointer : expr; at : position }
      (** a pointer of that type. One that is null is a failed check. *)
  | Arith of {
      op : Operator.arith;
      ty : Integer.t;
      lhs : expr;
      rhs : expr;
      at : position;
    }
      (** Both operands and the result have the type: there are no promotions.
          One that is unsigned wraps. What C23 leaves undefined for the operator
          is a failed check. *)
  | Bit_not of Integer.t * expr
  | Compare of Operator.compare * expr * expr
  | Is_nonzero of expr  (** of an integer or a pointer, as a [Bool] *)
  | Not of expr  (** of a [Bool] *)
  | Select of { condition : expr; then_ : expr; else_ : expr }
      (** evaluates only the one it selects *)

and place =
  | Local of local
  | Global of global
  | Deref of expr
  | Member of place * member

(** Names a loop or a block, for [Break]. Unique in a function. *)
type label = Label of int

type stmt =
  | Declare of local * expr option
      (** a new variable each time it is reached *)
  | Assign of place * expr
  | Call of { result : local option; callee : global; args : expr list }
      (** declares [result] *)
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
  | Block of stmt list
  | Return of expr option

type signature = { params : ty list; result : ty option }

type fn = {
  symbol : Symbol.t;
  params : local list;
  result : ty option;
  body : stmt list;  (** with a [result], its end is never reached *)
}

type variable = { symbol : Symbol.t; ty : ty; value : constant }
type struct_ = { id : Symbol.Struct_id.t; members : ty list }

type import =
  | Import_function of global * signature
  | Import_variable of global * ty

type t = {
  file : string;  (** that the positions are in, as a failed check names it *)
  structs : struct_ list;
      (** each after those that its members have in them by value *)
  imports : import list;
      (** every function and variable the module uses or defines, declared *)
  variables : variable list;
  functions : fn list;
}
