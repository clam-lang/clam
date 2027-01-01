(** The C that types and expressions become, as a tree, which {!C_print} writes.
    There is no tree for statements: `C_backend` writes those line by line.

    For `a[i] + 1`, where `%2` is the index after its check, it is a call of a
    function in `clam.h`:

    {v
    clam_add_int(clam_0_a.clam_0[clam_2_tmp], 1, clam_file, 2, 17)

    Call
     +- Name clam_add_int
     +- Index
     |   +- Member clam_0
     |   |   +- Name clam_0_a
     |   +- Name clam_2_tmp
     +- Integer_literal 1
     +- Integer_literal 2
     +- Integer_literal 17
    v} *)

type ty =
  | Void
  | Bool
  | Integer of Integer.t
  | Floating of Floating.t
  | Struct of string  (** by its tag: `struct clam_slice_int` *)
  | Union of string
  | Typedef of string  (** a name alone, as `clam_function` *)
  | Pointer of ty  (** `int*`, and `int ( *f)(int)` for one to a [Function] *)
  | Qualified of Qualifier.qualifiers * ty
      (** `const int`, or `int* const` for a pointer *)
  | Array of ty * int
      (** C's own, which is not a value: what a pointer to an array points to,
          and the member of the [Struct] that an array of the program is as a
          value *)
  | Function of { result : ty; params : ty list; is_variadic : bool }
  | Header_type of string
      (** a type of a header, as C writes it: `struct point` *)

and text =
  | Bytes of string
  | Units of { prefix : string; units : int iarray }
      (** of 16 or 32 bits, with the prefix `u` or `U` *)

and unary = Address | Deref | Negate | Bit_not | Not

and binary =
  | Arith of Operator.arith
  | Compare of Operator.compare
  | Floating_arith of Floating.operator

and expr =
  | Name of string
  | Header_name of string
      (** something of a C header, in parentheses: `(abs)`. If a macro with
          parameters has the name too, C does not read it as that. *)
  | Bool_literal of bool
  | Integer_literal of Integer.t * Z.t
  | Floating_literal of Floating.t * Floating.value
  | Text of text
  | Unary of unary * expr
  | Binary of expr * binary * expr
  | Cast of ty * expr
  | Alignof of ty
  | Sizeof of ty
  | Offsetof of ty * string  (** of the member with this name *)
  | Call of expr * expr list
  | Member of expr * string
  | Index of expr * expr
  | Compound of ty * init_item list
      (** a compound literal: [(struct clam_slice_int){clam_3_tmp, 2UL}] *)

(** What a variable can start as. Braces are not an expression in C. *)
and init = Value of expr | Braces of init_item list

and init_item = {
  designator : string option;  (** the member that it is for: `.clam_1 = ` *)
  init : init;
}
