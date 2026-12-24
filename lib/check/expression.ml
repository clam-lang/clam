open Ast
open State

(* Operators *)

type binary =
  | Arithmetic of Operator.arith
  | Comparison of Operator.compare
  | Logical_and
  | Logical_or

let classify : binary_op -> binary = function
  | Mul -> Arithmetic Mul
  | Div -> Arithmetic Div
  | Rem -> Arithmetic Rem
  | Add -> Arithmetic Add
  | Sub -> Arithmetic Sub
  | Shl -> Arithmetic Shl
  | Shr -> Arithmetic Shr
  | Bit_and -> Arithmetic Bit_and
  | Bit_xor -> Arithmetic Bit_xor
  | Bit_or -> Arithmetic Bit_or
  | Lt -> Comparison Lt
  | Gt -> Comparison Gt
  | Le -> Comparison Le
  | Ge -> Comparison Ge
  | Eq -> Comparison Eq
  | Ne -> Comparison Ne
  | And -> Logical_and
  | Or -> Logical_or

let arithmetic_operator op =
  match classify op with
  | Arithmetic op -> Some op
  | Comparison _ | Logical_and | Logical_or -> None

(* Literals *)

type literal = Number of Literal.t | Boolean of bool | Unsupported

(* What a literal's surroundings say about its type. *)
type context = Required of Ty.t | Not_required

(* `void` is no type for a literal, so beside an operand of that type it is
   what it would be alone, and the two differ. *)
let context_beside : Ty.t -> context = function
  | Void -> Not_required
  | (Int | Bool | Error) as ty -> Required ty

(* C gives a literal that does not fit `int` a wider type, which [number]
   reports until there is one. *)
let type_in : context -> Ty.t = function
  | Required ty -> ty
  | Not_required -> Int

let literal l =
  match Expr_lit.tokens l |> List.map (fun (t : Token.t) -> t.kind) with
  | [ Int_const text ] -> Number (Literal.integer text)
  | [ Char_const text ] -> Number (Literal.character text)
  | [ True ] -> Boolean true
  | [ False ] -> Boolean false
  | _ -> Unsupported

let for_all_present f a b =
  match (a, b) with Some a, Some b -> f a && f b | _ -> false

(* Whether an expression has no type of its own: a number with no suffix, or
   arithmetic on nothing but those. It takes the type its context requires. *)
let rec is_untyped = function
  | Expr_lit l -> (
      match literal l with
      | Number (Suffixed _) | Boolean _ | Unsupported -> false
      | Number (Value _ | Too_large | Not_implemented) -> true)
  | Expr_paren e ->
      Option.fold ~none:false ~some:is_untyped (Expr_paren.inner e)
  | Expr_prefix e -> (
      match (Expr_prefix.op e, Expr_prefix.operand e) with
      | Some (Plus | Negate | Bit_not), Some operand -> is_untyped operand
      | _ -> false)
  | Expr_binary e -> (
      match Option.map classify (Expr_binary.op e) with
      | Some (Arithmetic _) ->
          for_all_present is_untyped (Expr_binary.lhs e) (Expr_binary.rhs e)
      | Some (Comparison _ | Logical_and | Logical_or) | None -> false)
  | Expr_cond e ->
      for_all_present is_untyped (Expr_cond.then_ e) (Expr_cond.else_ e)
  | Expr_path _ | Expr_postfix _ | Expr_call _ | Expr_index _ | Expr_field _
  | Expr_slice _ | Expr_sizeof _ | Expr_alignof _ | Expr_compound _
  | Expr_macro _ | Expr_braced _ | Expr_error _ ->
      false

let number st e context (value : Literal.t) =
  match (type_in context, value) with
  | Error, _ -> invalid
  | Void, _ -> failwith "a literal where `void` is required"
  | Int, Value n when n <= Constant.max_int32 -> typed (Int n) Int
  | Bool, Value 0 -> typed (Bool false) Bool
  | Bool, Value 1 -> typed (Bool true) Bool
  | ((Int | Bool) as ty), (Value _ | Too_large) -> (
      match context with
      | Required _ -> reject st e (fun span -> Errors.does_not_fit span ty)
      | Not_required ->
          reject st e (fun span ->
              Diagnostic.not_implemented span
                "literals that do not fit `int` are"))
  | (Int | Bool), Not_implemented ->
      reject st e (fun span ->
          Diagnostic.not_implemented span "this character constant is")
  | (Int | Bool), Suffixed suffix ->
      reject st e (fun span ->
          Diagnostic.not_implemented span
            (Format.asprintf "the suffix `%s` is" suffix))

(* Names *)

type name = Local_or_global of Ty.t | Function_name of Ty.signature

(* What a symbol is. [None] when its declaration has been reported. *)
let kind_of (st : State.t) symbol =
  match
    (Symbols.find_opt symbol st.locals, Symbols.find_opt symbol st.values)
  with
  | Some ty, _ -> Some (Local_or_global ty)
  | None, Some { kind = Variable ty; _ } -> Some (Local_or_global ty)
  | None, Some { kind = Function signature; _ } ->
      Some (Function_name signature)
  | None, None -> None

let rec without_parens e =
  match e with
  | Expr_paren p ->
      Option.fold ~none:e ~some:without_parens (Expr_paren.inner p)
  | _ -> e

let symbol_of_path (st : State.t) p =
  Expr_path.path p |> Option.and_then (fun path -> Resolve.use path st.resolved)

let path st e p =
  match symbol_of_path st p with
  | None -> invalid
  | Some symbol -> (
      match kind_of st symbol with
      | None -> invalid
      | Some (Local_or_global ty) -> typed (Variable symbol) ty
      | Some (Function_name _) ->
          reject st e (fun span ->
              Diagnostic.not_implemented span "function pointers are"))

(* The variable that an expression names, to be changed. *)
let target st e =
  match without_parens e with
  | Expr_path p -> (
      match symbol_of_path st p with
      | None -> None
      | Some symbol -> (
          match kind_of st symbol with
          | Some (Local_or_global ty) -> Some (symbol, ty)
          | Some (Function_name _) ->
              ignore (reject st e Errors.not_a_variable);
              None
          | None -> None))
  | Expr_error _ -> None
  | _ ->
      ignore (reject st e Errors.not_a_variable);
      None

(* Expressions *)

(* Arithmetic is on `int` for now. *)
let arithmetic st e desc (ty : Ty.t) =
  match ty with
  | Int -> typed desc ty
  | Bool -> reject st e Errors.arithmetic_on_bool
  | Void -> reject st e Errors.not_a_value
  | Error -> invalid

let require st e ~expected (found : Typed.expr) =
  if Ty.agrees expected found.ty then found
  else reject st e (fun span -> Errors.mismatch span ~expected ~found:found.ty)

(* An expression where a type is required. *)
let rec expr st ~(expected : Ty.t) e =
  if is_untyped e then untyped st (Required expected) e
  else require st e ~expected (infer_present st e)

and sub st ~expected e = Option.fold ~none:invalid ~some:(expr st ~expected) e

(* An expression that [is_untyped], given its type. *)
and untyped st context e =
  let sub = Option.fold ~none:invalid ~some:(untyped st context) in
  let ty = type_in context in
  match e with
  (* Before the operands, which would be reported too. *)
  | (Expr_prefix _ | Expr_binary _) when Ty.agrees ty Bool ->
      arithmetic st e Invalid ty
  | Expr_lit l -> (
      match literal l with
      | Number value -> number st e context value
      | Boolean _ | Unsupported -> failwith "a literal with a type of its own")
  | Expr_paren p -> sub (Expr_paren.inner p)
  | Expr_prefix p -> prefix_arithmetic st e p ~operand:sub
  | Expr_binary b -> (
      let lhs = sub (Expr_binary.lhs b) in
      let rhs = sub (Expr_binary.rhs b) in
      match Option.map classify (Expr_binary.op b) with
      | Some (Arithmetic op) -> arithmetic st e (Arith (op, lhs, rhs)) ty
      | Some (Comparison _ | Logical_and | Logical_or) | None ->
          failwith "an operator that gives a type of its own")
  | Expr_cond c ->
      let condition = condition st (Expr_cond.condition c) in
      let then_ = sub (Expr_cond.then_ c) in
      let else_ = sub (Expr_cond.else_ c) in
      typed (Conditional { condition; then_; else_ }) ty
  | _ -> failwith "an expression with a type of its own"

(* An expression with nothing around it that requires a type. *)
and infer_present st e =
  if is_untyped e then untyped st Not_required e
  else
    match e with
    | Expr_lit l -> typed_literal st e l
    | Expr_path p -> path st e p
    | Expr_paren p -> infer st (Expr_paren.inner p)
    | Expr_prefix p -> prefix st e p
    | Expr_postfix p -> postfix st p
    | Expr_binary b -> binary st e b
    | Expr_cond c -> conditional st e c
    | Expr_call c -> call st c
    | Expr_index _ ->
        reject st e (fun span -> Diagnostic.not_implemented span "indexing is")
    | Expr_field _ ->
        reject st e (fun span ->
            Diagnostic.not_implemented span "member access is")
    | Expr_slice _ ->
        reject st e (fun span -> Diagnostic.not_implemented span "slicing is")
    (* [Resolve] has reported these. *)
    | Expr_sizeof _ | Expr_alignof _ | Expr_compound _ | Expr_macro _
    | Expr_braced _ | Expr_error _ ->
        invalid

and infer st e = Option.fold ~none:invalid ~some:(infer_present st) e

and typed_literal st e l =
  match literal l with
  | Boolean b -> typed (Bool b) Bool
  | Number value -> number st e Not_required value
  | Unsupported ->
      reject st e (fun span ->
          Diagnostic.not_implemented span "this kind of literal is")

(* Something used as true or false, which is any value for now. *)
and condition st e = value st e

and value st e =
  let value = infer st e in
  match (value.ty, e) with
  | Void, Some e -> reject st e Errors.not_a_value
  | (Void | Int | Bool | Error), _ -> value

and prefix_arithmetic st e p ~operand =
  let value : Typed.expr = operand (Expr_prefix.operand p) in
  let desc : Typed.desc =
    match Expr_prefix.op p with
    | Some Negate -> Negate value
    | Some Bit_not -> Bit_not value
    | _ -> value.desc
  in
  arithmetic st e desc value.ty

and prefix st e p =
  match Expr_prefix.op p with
  | Some (Plus | Negate | Bit_not) ->
      prefix_arithmetic st e p ~operand:(infer st)
  | Some Not -> typed (Not (condition st (Expr_prefix.operand p))) Bool
  | Some Pre_increment -> step st (Expr_prefix.operand p) Typed.Up Typed.After
  | Some Pre_decrement -> step st (Expr_prefix.operand p) Typed.Down Typed.After
  | Some (Address_of | Dereference) ->
      reject st e (fun span -> Diagnostic.not_implemented span "pointers are")
  | None -> invalid

and postfix st p =
  match Expr_postfix.op p with
  | Some Post_increment ->
      step st (Expr_postfix.operand p) Typed.Up Typed.Before
  | Some Post_decrement ->
      step st (Expr_postfix.operand p) Typed.Down Typed.Before
  | None -> invalid

and step st operand direction value =
  match operand with
  | None -> invalid
  | Some e -> (
      match target st e with
      | None -> invalid
      | Some (variable, ty) ->
          arithmetic st e (Step { variable; direction; value }) ty)

and binary st e b =
  let lhs = Expr_binary.lhs b and rhs = Expr_binary.rhs b in
  match Option.map classify (Expr_binary.op b) with
  | None -> invalid
  | Some Logical_and -> typed (And (condition st lhs, condition st rhs)) Bool
  | Some Logical_or -> typed (Or (condition st lhs, condition st rhs)) Bool
  | Some (Arithmetic op) ->
      let operator = Operator.arith_text op in
      let lhs, rhs, ty = same_type st e ~operator lhs rhs in
      arithmetic st e (Arith (op, lhs, rhs)) ty
  | Some (Comparison op) -> comparison st e op lhs rhs

and comparison st e op lhs rhs =
  let operator = Operator.compare_text op in
  let lhs, rhs, ty = same_type st e ~operator lhs rhs in
  match ty with
  | Int | Bool -> typed (Compare (op, lhs, rhs)) Bool
  | Void -> reject st e Errors.not_a_value
  | Error -> typed Invalid Bool

(* Two operands that must have one type. If one alone is untyped, it takes the
   other's. *)
and same_type st e ~operator lhs rhs =
  let lhs, rhs =
    match (lhs, rhs) with
    | Some a, Some b when is_untyped a && not (is_untyped b) ->
        let rhs = infer_present st b in
        (untyped st (context_beside rhs.ty) a, rhs)
    | Some a, Some b when is_untyped b && not (is_untyped a) ->
        let lhs = infer_present st a in
        (lhs, untyped st (context_beside lhs.ty) b)
    | _ ->
        let lhs = infer st lhs in
        (lhs, infer st rhs)
  in
  (lhs, rhs, common_type st e ~operator lhs rhs)

and common_type st e ~operator (lhs : Typed.expr) (rhs : Typed.expr) =
  match (lhs.ty, rhs.ty) with
  | Error, _ | _, Error -> Error
  | a, b when Ty.agrees a b -> a
  | a, b ->
      (reject st e (fun span ->
           Errors.operands_differ span ~operator ~lhs:a ~rhs:b))
        .ty

and conditional st e c =
  let condition = condition st (Expr_cond.condition c) in
  let then_, else_, ty =
    same_type st e ~operator:"?:" (Expr_cond.then_ c) (Expr_cond.else_ c)
  in
  typed (Conditional { condition; then_; else_ }) ty

and call st c =
  match Option.map without_parens (Expr_call.callee c) with
  | Some (Expr_path p as callee) -> (
      match
        symbol_of_path st p
        |> Option.and_then (fun symbol ->
            kind_of st symbol |> Option.map (fun kind -> (symbol, kind)))
      with
      | Some (symbol, Function_name signature) ->
          call_function st c symbol signature
      | Some (_, Local_or_global _) ->
          arguments_alone st c;
          reject st callee Errors.not_a_function
      | None ->
          arguments_alone st c;
          invalid)
  | Some callee ->
      arguments_alone st c;
      reject st callee Errors.not_a_name
  | None -> invalid

(* The arguments of a call whose function is not known. A literal among them
   has no type to take, which is not an error of its own. *)
and arguments_alone st c =
  Expr_call.args c |> List.iter (fun e -> ignore (expr st ~expected:Error e))

and call_function st c callee signature =
  let args = Expr_call.args c in
  if Ty.has_unknown_params signature then (
    arguments_alone st c;
    typed Invalid signature.result)
  else if List.compare_lengths args signature.params <> 0 then (
    arguments_alone st c;
    span c
    |> Option.iter (fun span ->
        report st
          (Errors.argument_count span ~signature ~found:(List.length args)));
    typed Invalid signature.result)
  else
    let args =
      List.map2 (fun expected e -> expr st ~expected e) signature.params args
    in
    typed (Call { callee; args }) signature.result
