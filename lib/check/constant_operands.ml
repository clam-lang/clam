open Ast

type cast = { into : Ty.t; operand : expr }
type name = Constant of Interface.constant | Variable | Other

type names = {
  named : expr -> name;
  cast : expr -> cast option;
  has_value : expr -> bool;
}

type literal = Integer | Floating | Pointer

let literal_of l =
  match Expr_lit.tokens l with
  | { kind = Float_const _; _ } :: _ -> Floating
  | { kind = Nullptr | String _; _ } :: _ -> Pointer
  | _ -> Integer

let is_floating_literal e =
  match Uses.without_parens e with
  | Expr_lit l -> literal_of l = Floating
  | _ -> false

let is_floating : Interface.constant -> bool = function
  | Floating_constant { origin = Clam_constant; _ } -> true
  | Floating_constant { origin = C_macro _; _ }
  | Integer_constant _ | Bool_constant _ | Enumerator _ | Enum_constant _
  | C_string _ | Null ->
      false

(* A macro that C has no constant for, also in the argument of a call. *)
let no_constant { named; _ } e : Constant.forbidden option =
  find_all expr (expr_syntax e)
  |> List.find_map (fun e ->
      match (e, named e) with
      | ( Expr_path _,
          Constant (Floating_constant { origin = C_macro Not_in_constant; _ }) )
        ->
          Some { Constant.at = State.expr_span e; operand = Not_a_constant }
      | _ -> None)

(* The first operand of [e] that cannot be in an integer constant expression.
   What is not evaluated counts too, as in C. What C does not have, as `"ab".len`,
   `p ?? q` and a call of a `constexpr` function, is a value. *)
let rec operand names ~whole e : Constant.forbidden option =
  let inside = Option.and_then (operand names ~whole) in
  let first operands = List.find_map inside operands in
  let found operand = Some { Constant.at = State.expr_span e; operand } in
  match e with
  | Expr_lit l -> (
      match literal_of l with
      | Floating -> found (Floating_operand { whole })
      | Pointer -> found Not_a_constant
      | Integer -> None)
  | Expr_path _ -> (
      match names.named e with
      | Constant constant when is_floating constant ->
          found (Floating_operand { whole })
      | Variable -> found Not_a_constant
      | Constant _ | Other -> None)
  | Expr_cast _ | Expr_call _ -> (
      match names.cast e with
      | Some { into = Integer _; operand } when is_floating_literal operand ->
          if names.has_value e then None else found Does_not_fit
      | Some { into = Floating _; _ } -> found (Floating_operand { whole })
      | Some { operand; _ } -> inside (Some operand)
      | None -> None)
  | Expr_paren p -> inside (Expr_paren.inner p)
  | Expr_prefix p -> inside (Expr_prefix.operand p)
  | Expr_binary b when Expr_binary.op b = Some Null_coalesce -> None
  | Expr_binary b -> first [ Expr_binary.lhs b; Expr_binary.rhs b ]
  | Expr_cond c ->
      first [ Expr_cond.condition c; Expr_cond.then_ c; Expr_cond.else_ c ]
  | Expr_postfix _ | Expr_index _ | Expr_member _ | Expr_slice _ | Expr_sizeof _
  | Expr_alignof _ | Expr_compound _ | Expr_macro _ | Expr_braced _
  | Expr_error _ ->
      None

let check names ~whole e =
  let found =
    match no_constant names e with
    | Some found -> Some found
    | None -> operand names ~whole e
  in
  match found with
  | None -> Ok ()
  | Some forbidden -> Error (Constant.Forbidden forbidden)
