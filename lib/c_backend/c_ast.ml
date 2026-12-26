(** The C that types and expressions become. *)

type ty =
  | Void
  | Bool
  | Integer of Integer.t
  | Floating of Floating.t
  | Struct of string
  | Function  (** `clam_function`, which every pointer to a function is *)
  | Pointer of ty
  | Array of ty * int option
  | Pointer_to_function of { result : ty; params : ty list; is_variadic : bool }
  | Typeof of expr
  | Typeof_header of string  (** a type as a C header writes it *)

and text =
  | Bytes of string
  | Units of { prefix : string; units : int list }  (** of 16 or 32 bits *)

and unary = Address | Deref | Negate | Bit_not | Not

and binary =
  | Arith of Operator.arith
  | Compare of Operator.compare
  | Floating_arith of Floating.operator

and expr =
  | Name of string
  | Header_name of string  (** can be a macro's too, which it is not read as *)
  | Header_text of string  (** what a macro stands for *)
  | Bool_literal of bool
  | Integer_literal of Integer.t * Z.t
  | Floating_literal of Floating.t * Floating.value
  | Text of text
  | Unary of unary * expr
  | Binary of expr * binary * expr
  | Conditional of expr * expr * expr
  | Cast of ty * expr
  | Alignof of ty
  | Call of expr * expr list
  | Member of expr * string
  | Index of expr * expr
  | Compound of ty * field list  (** `(ty){...}` *)

(** What a variable can start as. Braces are not an expression in C. *)
and init = Value of expr | Braces of field list

and field = { designator : string option; init : init }
