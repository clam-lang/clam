(** A small typed language with no sugar, between the typed tree and the
    backends. Expressions have no effects, except that evaluating one can fail a
    check. Everything else is a statement, in the order it happens. *)

type ty = Int32 | Bool

type local = { index : int; name : string; ty : ty }
(** [index] is unique in a function; [name] is for people. *)

type global =
  | Native of Symbol.t
  | C_symbol of string  (** a function or variable of that name in C *)

type constant = Int32_value of int | Bool_value of bool

type expr =
  | Constant of constant
  | Local of local
  | Global of global
  | Arith of Operator.arith * expr * expr
      (** on [Int32]. What C23 leaves undefined for the operator is a failed
          check. *)
  | Bit_not of expr
  | Compare of Operator.compare * expr * expr
  | Is_nonzero of expr  (** of an [Int32], as a [Bool] *)
  | Not of expr  (** of a [Bool] *)
  | Select of { condition : expr; then_ : expr; else_ : expr }
      (** evaluates only the one it selects *)

type place = Local_place of local | Global_place of global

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

type variable = { symbol : Symbol.t; value : constant }

type import =
  | Import_function of global * signature
  | Import_variable of global * ty

type t = {
  imports : import list;
      (** every function and variable the module uses or defines, declared *)
  variables : variable list;
  functions : fn list;
}
