open Ast

type cast = { into : Ty.t; operand : expr }

type name =
  | Constant of Interface.constant
  | Function of { name : string; constexpr : Interface.constexpr }
  | Variable
  | Other

type names = {
  named : expr -> name;
  cast : expr -> cast option;
  has_value : cast -> bool;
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

(* What an expression is for. An [Argument] of a `constexpr` function, and the
   operand of an operator that only Clam has, can have any type. So there a
   floating number, a pointer and a struct are values. *)
type context = Integer_constant of { whole : Ty.t } | Argument

(* The first part of [e] that cannot be in an integer constant expression, where
   [e] is in [context]. What is not evaluated counts too, as in C. So what is
   evaluated has been found to have a value, and most of the arms with
   [Not_a_constant] are for the other parts: [Constant] has no value for them
   either. *)
let rec forbidden names context e : Constant.forbidden option =
  let in_ context = Option.and_then (forbidden names context) in
  let inside = in_ context in
  let first operands = List.find_map inside operands in
  let found operand = Some { Constant.at = State.expr_span e; operand } in
  let only_in_argument operand =
    match context with Integer_constant _ -> found operand | Argument -> None
  in
  let floating () =
    match context with
    | Integer_constant { whole } -> found (Floating_operand { whole })
    | Argument -> None
  in
  match e with
  | Expr_lit l -> (
      match literal_of l with
      | Floating -> floating ()
      | Pointer -> only_in_argument Not_a_constant
      | Integer -> None)
  | Expr_path _ -> (
      match names.named e with
      | Constant constant when is_floating constant -> floating ()
      | Function _ -> only_in_argument Not_a_constant
      | Variable -> found Not_a_constant
      | Constant _ | Other -> None)
  | Expr_cast _ | Expr_call _ -> (
      match (names.cast e, e) with
      | Some cast, _ -> in_cast names context e cast
      | None, Expr_call c -> in_call names e c
      | None, _ -> None)
  | Expr_paren p -> inside (Expr_paren.inner p)
  | Expr_prefix p -> (
      match Expr_prefix.op p with
      | Some (Plus | Negate | Bit_not | Not) | None ->
          inside (Expr_prefix.operand p)
      (* `&twice` is an argument, and `&counter` has a variable in it. *)
      | Some Address_of -> (
          match only_in_argument Not_a_constant with
          | Some found -> Some found
          | None -> inside (Expr_prefix.operand p))
      | Some (Dereference | Pre_increment | Pre_decrement) ->
          found Not_a_constant)
  | Expr_postfix p -> (
      match Expr_postfix.op p with
      (* C does not have `p!` and `p ?? q`, which have a value if `p` does. *)
      | Some Assert_present | None -> in_ Argument (Expr_postfix.operand p)
      | Some (Post_increment | Post_decrement) -> found Not_a_constant)
  | Expr_binary b -> (
      let operands = [ Expr_binary.lhs b; Expr_binary.rhs b ] in
      match Expr_binary.op b with
      | Some Null_coalesce -> List.find_map (in_ Argument) operands
      | Some (Arithmetic _ | Comparison _ | Logical_and | Logical_or) | None ->
          first operands)
  | Expr_cond c ->
      first [ Expr_cond.condition c; Expr_cond.then_ c; Expr_cond.else_ c ]
  (* None has a value where it is evaluated, whatever it is a part of. In C that
     is so for `"abc"[1]` and `ORIGIN.x` too. C has no `"abc".len` and no
     `"abc"[0..2]`, and they follow the others. *)
  | Expr_index _ | Expr_member _ | Expr_slice _ -> found Not_a_constant
  | Expr_compound c -> (
      match only_in_argument Not_a_constant with
      | Some found -> Some found
      | None ->
          Expr_compound.initializer_ c |> Option.and_then (in_braces names))
  | Expr_braced b -> in_braces names b
  (* `#to_enum(Colour, 1)` is Clam's own, and a value if its operand is one. *)
  | Expr_macro m -> in_macro names m
  (* They do not evaluate their operand, and are not implemented. What is wrong
     with an [Expr_error] has been reported. *)
  | Expr_sizeof _ | Expr_alignof _ | Expr_error _ -> None

and in_cast names context e ({ into; operand } as cast) =
  let found operand = Some { Constant.at = State.expr_span e; operand } in
  match (context, into) with
  | Integer_constant _, Integer _ when is_floating_literal operand ->
      if names.has_value cast then None else found Does_not_fit
  | Integer_constant { whole }, Floating _ -> found (Floating_operand { whole })
  | (Integer_constant _ | Argument), _ -> forbidden names context operand

(* A call of a `constexpr` function is a value if its arguments are, as it has
   one where it is evaluated. C has no such functions, and no other call is a
   constant in C. *)
and in_call names e c =
  let found operand = Some { Constant.at = State.expr_span e; operand } in
  match Expr_call.callee c |> Option.map names.named with
  | Some (Function { constexpr = Constexpr; _ }) ->
      List.find_map (forbidden names Argument) (Expr_call.args c)
  | Some (Function { constexpr = Not_constexpr; name }) ->
      found (Not_constexpr name)
  | Some (Constant _ | Variable | Other) | None -> found Not_a_constant

and in_braces names b =
  Expr_braced.items b
  |> List.find_map (fun item ->
      Init_item.value item |> Option.and_then (forbidden names Argument))

and in_macro names m =
  let argument = function
    | Operand_expr e -> forbidden names Argument e
    | Operand_type_or_expr e ->
        Type_or_expr.as_expr e |> Option.and_then (forbidden names Argument)
    | Operand_type _ -> None
  in
  match Expr_macro.arguments m with
  | Arguments operands -> List.find_map argument operands
  | No_arguments | String_argument _ -> None

(* What is not allowed in any context comes before a floating operand. The help
   for that one is a `constexpr` constant of the whole, which cannot have a
   variable in it either. *)
let check names ~whole e =
  let find_first finds = List.find_map (fun find -> find e) finds in
  match
    find_first
      [
        no_constant names;
        forbidden names Argument;
        forbidden names (Integer_constant { whole });
      ]
  with
  | None -> Ok ()
  | Some forbidden -> Error (Constant.Forbidden forbidden)
