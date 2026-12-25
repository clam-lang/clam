open Ast
open State

(* Operators *)

type binary =
  | Arithmetic of Operator.arith
  | Comparison of Operator.compare
  | Logical_and
  | Logical_or
  | Default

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
  | Default_to -> Default

let arithmetic_operator op =
  match classify op with
  | Arithmetic op -> Some op
  | Comparison _ | Logical_and | Logical_or | Default -> None

(* Literals *)

type literal =
  | Number of Literal.t
  | Boolean of bool
  | Null_pointer
  | Unsupported

(* What a literal's surroundings say about its type. *)
type context = Required of Ty.t | Not_required

(* Where the type is none that a number has, a literal is what it would be
   alone, and the two differ. *)
let context_of : Ty.t -> context = function
  | (Int | Bool | Error) as ty -> Required ty
  | Void | Pointer _ | Optional _ | Nullptr | Struct _ -> Not_required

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
  | [ Nullptr ] -> Null_pointer
  | _ -> Unsupported

let for_all_present f a b =
  match (a, b) with Some a, Some b -> f a && f b | _ -> false

(* Whether an expression has no type of its own: a number with no suffix, or
   arithmetic on nothing but those. It takes the type its context requires. *)
let rec is_untyped = function
  | Expr_lit l -> (
      match literal l with
      | Number (Suffixed _) | Boolean _ | Null_pointer | Unsupported -> false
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
      | Some (Comparison _ | Logical_and | Logical_or | Default) | None -> false
      )
  | Expr_cond e ->
      for_all_present is_untyped (Expr_cond.then_ e) (Expr_cond.else_ e)
  | Expr_path _ | Expr_postfix _ | Expr_call _ | Expr_index _ | Expr_field _
  | Expr_slice _ | Expr_sizeof _ | Expr_alignof _ | Expr_compound _
  | Expr_macro _ | Expr_braced _ | Expr_error _ ->
      false

let number st e context (value : Literal.t) =
  match (type_in context, value) with
  | Error, _ -> invalid
  | (Void | Pointer _ | Optional _ | Nullptr | Struct _), _ ->
      failwith "a number where a number cannot be"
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

type name =
  | Local_or_global of Ty.t
  | Function_name of Ty.signature
  | Type_name

(* What a symbol is. [None] when its declaration has been reported. *)
let kind_of (st : State.t) symbol =
  match
    ( Symbols.find_opt symbol st.locals,
      Symbols.find_opt symbol st.interface.values )
  with
  | Some ty, _ -> Some (Local_or_global ty)
  | None, Some { kind = Variable ty; _ } -> Some (Local_or_global ty)
  | None, Some { kind = Function signature; _ } ->
      Some (Function_name signature)
  | None, None
    when Symbols.mem symbol st.local_types
         || Symbols.mem symbol st.interface.types ->
      Some Type_name
  | None, None -> None

let rec without_parens e =
  match e with
  | Expr_paren p ->
      Option.fold ~none:e ~some:without_parens (Expr_paren.inner p)
  | _ -> e

let symbol_of_path (st : State.t) p =
  Expr_path.path p |> Option.and_then (fun path -> Resolve.use path st.resolved)

(* Members *)

let find_member st id name =
  let fields =
    Ty.Struct_id.Map.find_opt id (structs st) |> Option.value ~default:[]
  in
  let rec go index = function
    | [] -> None
    | ({ name = found; ty } : Ty.field) :: _ when String.equal found name ->
        Some ({ Typed.index; name }, ty)
    | _ :: rest -> go (index + 1) rest
  in
  go 0 fields

let rec zero st (ty : Ty.t) : Typed.expr =
  match ty with
  | Int -> typed (Int 0) ty
  | Bool -> typed (Bool false) ty
  | Optional _ | Nullptr -> typed Null ty
  | Struct id ->
      let member index ({ name; ty } : Ty.field) =
        ({ Typed.index; name }, zero st ty)
      in
      let fields = Ty.Struct_id.Map.find id (structs st) in
      typed (Members (List.mapi member fields)) ty
  | Error -> invalid
  | Void | Pointer _ -> failwith "a type with no zero"

let zero_at st span ty =
  if Ty.has_zero (structs st) ty then zero st ty
  else (
    report st (Errors.no_zero span ty);
    invalid)

(* Expressions *)

let is_pointer : Ty.t -> bool = function
  | Pointer _ | Optional _ -> true
  | Int | Bool | Void | Nullptr | Struct _ | Error -> false

let pointer_arithmetic st e =
  reject st e (fun span ->
      Diagnostic.not_implemented span "pointer arithmetic is")

(* Arithmetic is on `int` for now. *)
let arithmetic st e desc (ty : Ty.t) =
  match ty with
  | Int -> typed desc ty
  | Bool -> reject st e Errors.arithmetic_on_bool
  | Void -> reject st e Errors.not_a_value
  | Pointer _ | Optional _ -> pointer_arithmetic st e
  | Nullptr | Struct _ -> reject st e (fun span -> Errors.no_arithmetic span ty)
  | Error -> invalid

let require st e ~expected (found : Typed.expr) =
  if Ty.agrees expected found.ty then found
  else if Ty.coerces ~from:found.ty ~into:expected then
    typed (Coerce found) expected
  else reject st e (fun span -> Errors.mismatch span ~expected ~found:found.ty)

(* What an expression is before it is used. *)
type located =
  | In_place of Typed.place * Ty.t
  | Value of Typed.expr  (** in no place of its own, as what a call returns *)

(* The members that a value with no designator can be for, the next one first. *)
type rest = Known of (Typed.member * Ty.t) list | Unknown

let not_implemented_at st node what =
  span node
  |> Option.iter (fun span -> report st (Diagnostic.not_implemented span what));
  None

(* An expression where a type is required. *)
let rec expr st ~(expected : Ty.t) e =
  match e with
  | Expr_braced b -> braced st b ~expected
  | _ ->
      let found =
        if is_untyped e then untyped st (context_of expected) e
        else infer_present st e
      in
      require st e ~expected found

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
      | Boolean _ | Null_pointer | Unsupported ->
          failwith "a literal with a type of its own")
  | Expr_paren p -> sub (Expr_paren.inner p)
  | Expr_prefix p -> prefix_arithmetic st e p ~operand:sub
  | Expr_binary b -> (
      let lhs = sub (Expr_binary.lhs b) in
      let rhs = sub (Expr_binary.rhs b) in
      match Option.map classify (Expr_binary.op b) with
      | Some (Arithmetic op) -> arithmetic st e (Arith (op, lhs, rhs)) ty
      | Some (Comparison _ | Logical_and | Logical_or | Default) | None ->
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
    | Expr_path _ | Expr_field _ -> load (locate st e)
    | Expr_paren p -> infer st (Expr_paren.inner p)
    | Expr_prefix p -> prefix st e p
    | Expr_postfix p -> postfix st e p
    | Expr_binary b -> binary st e b
    | Expr_cond c -> conditional st e c
    | Expr_call c -> call st c
    | Expr_index _ ->
        reject st e (fun span -> Diagnostic.not_implemented span "indexing is")
    | Expr_compound c -> compound st c
    | Expr_braced _ -> reject st e Errors.braced_unknown
    | Expr_slice _ ->
        reject st e (fun span -> Diagnostic.not_implemented span "slicing is")
    (* [Resolve] has reported these. *)
    | Expr_sizeof _ | Expr_alignof _ | Expr_macro _ | Expr_error _ -> invalid

and infer st e = Option.fold ~none:invalid ~some:(infer_present st) e

and typed_literal st e l =
  match literal l with
  | Boolean b -> typed (Bool b) Bool
  | Number value -> number st e Not_required value
  | Null_pointer -> typed Null Nullptr
  | Unsupported ->
      reject st e (fun span ->
          Diagnostic.not_implemented span "this kind of literal is")

(* Places *)

and load = function
  | In_place (place, ty) -> typed (Load place) ty
  | Value value -> value

and locate st e =
  match e with
  | Expr_path p -> locate_path st e p
  | Expr_paren p ->
      Expr_paren.inner p |> Option.fold ~none:(Value invalid) ~some:(locate st)
  | Expr_prefix p when Expr_prefix.op p = Some Dereference ->
      let pointer = infer st (Expr_prefix.operand p) in
      dereference st e pointer
  | Expr_field f -> locate_member st f
  | _ -> Value (infer_present st e)

and locate_path st e p =
  match
    symbol_of_path st p
    |> Option.and_then (fun symbol ->
        kind_of st symbol |> Option.map (fun kind -> (symbol, kind)))
  with
  | None -> Value invalid
  | Some (symbol, Local_or_global ty) -> In_place (Variable symbol, ty)
  | Some (_, Function_name _) ->
      Value
        (reject st e (fun span ->
             Diagnostic.not_implemented span "function pointers are"))
  | Some (_, Type_name) -> Value (reject st e Errors.type_as_value)

and dereference st e (pointer : Typed.expr) =
  let rejected diagnostic = Value (reject st e diagnostic) in
  match pointer.ty with
  | Pointer Void -> rejected Errors.void_pointer
  | Pointer ty -> In_place (Deref pointer, ty)
  | Optional _ as ty -> rejected (fun span -> Errors.optional_pointer span ty)
  | (Int | Bool | Void | Nullptr | Struct _) as ty ->
      rejected (fun span -> Errors.not_a_pointer span ty)
  | Error -> Value invalid

(* `.` looks through any number of pointers. *)
and through_pointers st e located =
  match located with
  | In_place (_, Pointer _) | Value { ty = Pointer _; _ } ->
      through_pointers st e (dereference st e (load located))
  | In_place _ | Value _ -> located

and locate_member st f =
  match (Expr_field.base f, Expr_field.name f) with
  | Some base, Some token -> (
      let located = locate st base |> through_pointers st base in
      let ty = match located with In_place (_, ty) | Value { ty; _ } -> ty in
      match member st base token ty with
      | None -> Value invalid
      | Some (member, ty) -> (
          match located with
          | In_place (place, _) -> In_place (Member (place, member), ty)
          | Value value -> Value (typed (Member_of { value; member }) ty)))
  | _ -> Value invalid

(* The member that a token names in a value of type [ty], which [base] has. *)
and member st base (token : Token.t) (ty : Ty.t) =
  let rejected diagnostic =
    ignore (reject st base diagnostic);
    None
  in
  match (ty, Token.name token) with
  | Struct id, Some name -> (
      match find_member st id name with
      | Some found -> Some found
      | None ->
          report st (Errors.no_member token.span ~name ty);
          None)
  | Optional _, _ -> rejected (fun span -> Errors.optional_pointer span ty)
  | (Int | Bool | Void | Pointer _ | Nullptr), _ ->
      rejected (fun span -> Errors.no_members span ty)
  | Error, _ | _, None -> None

(* The place of an expression, which must have one: [otherwise] says so. *)
and place st e ~otherwise =
  match (locate st e, without_parens e) with
  | In_place (place, ty), _ -> Some (place, ty)
  | Value { ty = Error; _ }, _ -> None
  | Value _, Expr_compound _ ->
      ignore
        (reject st e (fun span ->
             Diagnostic.not_implemented span
               "changing or pointing to a compound literal is"));
      None
  | Value _, _ ->
      ignore (reject st e otherwise);
      None

and target st e =
  let is_function =
    match without_parens e with
    | Expr_path p -> (
        match symbol_of_path st p |> Option.and_then (kind_of st) with
        | Some (Function_name _) -> true
        | Some (Local_or_global _ | Type_name) | None -> false)
    | _ -> false
  in
  if is_function then (
    ignore (reject st e Errors.not_a_variable);
    None)
  else place st e ~otherwise:Errors.not_a_variable

and address_of st operand =
  match operand with
  | None -> invalid
  | Some e -> (
      match place st e ~otherwise:Errors.no_address with
      | Some (place, ty) -> typed (Address_of place) (Pointer ty)
      | None -> invalid)

(* Braced initializers *)

and compound st c =
  let ty = compound_type st (Expr_compound.ty c) in
  Expr_compound.initializer_ c
  |> Option.fold ~none:invalid ~some:(braced st ~expected:ty)

and compound_type st : operand option -> Ty.t = function
  | Some (Operand_type written) -> value_type st written
  | Some (Operand_either operand) -> (
      match (Type_or_expr.groups operand, Type_or_expr.path operand) with
      | [], Some path -> value_type_named st path
      | [], None -> Error
      | _ :: _, _ ->
          not_implemented_at st operand "arrays are"
          |> Option.value ~default:Ty.Error)
  | Some (Operand_expr e) -> (reject st e Interface.not_a_type).ty
  | None -> Error

and braced st b ~(expected : Ty.t) =
  match (expected, span b) with
  | Struct id, Some span -> braced_struct st b span id
  | (Int | Bool | Void | Pointer _ | Optional _ | Nullptr), Some span ->
      values_alone st b;
      report st (Errors.braced_scalar span expected);
      invalid
  | Error, _ | _, None ->
      values_alone st b;
      invalid

(* The values of a braced initializer whose type is not known. *)
and values_alone st b =
  Expr_braced.items b
  |> List.iter (fun item ->
      ignore (sub st ~expected:Error (Init_item.value item)))

and braced_struct st b span id =
  let fields =
    Ty.Struct_id.Map.find_opt id (structs st) |> Option.value ~default:[]
  in
  let members =
    fields
    |> List.mapi (fun index ({ name; ty } : Ty.field) ->
        ({ Typed.index; name }, ty))
  in
  let given, _ =
    Expr_braced.items b
    |> List.fold ~init:([], Known members) (fun (given, rest) item ->
        match initialized st id item ~rest ~given with
        | Some (member, value) ->
            ((member, value) :: given, Known (members_after member members))
        | None -> (given, Unknown))
  in
  let zero_unless_reported ty =
    (* What was reported may have been for this member. *)
    if List.compare_lengths given (Expr_braced.items b) = 0 then
      zero_at st span ty
    else invalid
  in
  let zeros =
    members
    |> List.filter (fun (member, _) -> not (is_given member given))
    |> List.map (fun (member, ty) -> (member, zero_unless_reported ty))
  in
  typed (Members (List.rev_append given zeros)) (Struct id)

and is_given (member : Typed.member) given =
  List.exists
    (fun ((other : Typed.member), _) -> other.index = member.index)
    given

and members_after (member : Typed.member) members =
  List.filter
    (fun ((other : Typed.member), _) -> other.index > member.index)
    members

(* The member that an item gives a value, and the value. [None] when the item
   was reported, after which the member that comes next is not known. *)
and initialized st id item ~rest ~given =
  let member =
    match Init_item.designators item with
    | [] -> positional st id item ~rest
    | [ designator ] -> designated st id designator
    | _ :: _ :: _ -> not_implemented_at st item "nested designators are"
  in
  match member with
  | Some (member, _) when is_given member given ->
      ignore (sub st ~expected:Error (Init_item.value item));
      not_implemented_at st item "giving a member a second value is"
  | Some (member, ty) ->
      member_value st item ty |> Option.map (fun value -> (member, value))
  | None ->
      ignore (sub st ~expected:Error (Init_item.value item));
      None

(* C lets the braces of a member that is a struct be left out. *)
and member_value st item (ty : Ty.t) =
  match (ty, Init_item.value item) with
  | _, None -> Some invalid
  | _, Some (Expr_braced _ as e) -> Some (expr st ~expected:ty e)
  | Struct _, Some e -> (
      let found = infer_present st e in
      match found.ty with
      | Struct _ | Error -> Some (require st e ~expected:ty found)
      | Int | Bool | Void | Pointer _ | Optional _ | Nullptr ->
          not_implemented_at st item
            "leaving out the braces around the members of a struct is")
  | _, Some e -> Some (expr st ~expected:ty e)

(* As in C, a value with no designator is for the member after the last one. *)
and positional st id item ~rest =
  match rest with
  | Known (next :: _) -> Some next
  | Known [] ->
      span item
      |> Option.iter (fun span ->
          report st (Errors.too_many_members span (Struct id)));
      None
  | Unknown -> None

and designated st id designator =
  match Designator.designation designator with
  | Some (Designate_member token) -> (
      match Token.name token with
      | None -> None
      | Some name -> (
          match find_member st id name with
          | Some found -> Some found
          | None ->
              report st (Errors.no_member token.span ~name (Struct id));
              None))
  | Some (Designate_index _) -> not_implemented_at st designator "arrays are"
  | None -> None

(* Something used as true or false. *)
and condition st e =
  let value : Typed.expr = value st e in
  match (value.ty, e) with
  | (Struct _ as ty), Some e ->
      reject st e (fun span -> Errors.not_a_condition span ty)
  | (Int | Bool | Void | Pointer _ | Optional _ | Nullptr | Struct _ | Error), _
    ->
      value

and value st e =
  let value : Typed.expr = infer st e in
  match (value.ty, e) with
  | Void, Some e -> reject st e Errors.not_a_value
  | (Int | Bool | Void | Pointer _ | Optional _ | Nullptr | Struct _ | Error), _
    ->
      value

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
  | Some Address_of -> address_of st (Expr_prefix.operand p)
  | Some Dereference -> load (locate st e)
  | None -> invalid

and postfix st e p =
  match Expr_postfix.op p with
  | Some Post_increment ->
      step st (Expr_postfix.operand p) Typed.Up Typed.Before
  | Some Post_decrement ->
      step st (Expr_postfix.operand p) Typed.Down Typed.Before
  | Some Assert_present ->
      reject st e (fun span ->
          Diagnostic.not_implemented span "a postfix `!` is")
  | None -> invalid

and step st operand direction value =
  match operand with
  | None -> invalid
  | Some e -> (
      match target st e with
      | None -> invalid
      | Some (target, ty) ->
          arithmetic st e (Step { target; direction; value }) ty)

and binary st e b =
  let lhs = Expr_binary.lhs b and rhs = Expr_binary.rhs b in
  match Option.map classify (Expr_binary.op b) with
  | None -> invalid
  | Some Logical_and -> typed (And (condition st lhs, condition st rhs)) Bool
  | Some Logical_or -> typed (Or (condition st lhs, condition st rhs)) Bool
  | Some Default ->
      reject st e (fun span -> Diagnostic.not_implemented span "`??` is")
  | Some (Arithmetic op) ->
      let lhs, rhs = operands st lhs rhs in
      if is_pointer lhs.ty || is_pointer rhs.ty then pointer_arithmetic st e
      else
        let operator = Operator.arith_text op in
        let lhs, rhs, ty = common_type st e ~operator lhs rhs in
        arithmetic st e (Arith (op, lhs, rhs)) ty
  | Some (Comparison op) -> comparison st e op lhs rhs

and comparison st e op lhs rhs =
  let operator = Operator.compare_text op in
  let lhs, rhs, ty = same_type st e ~operator lhs rhs in
  match ty with
  | Int | Bool -> typed (Compare (op, lhs, rhs)) Bool
  | Pointer _ | Optional _ | Nullptr -> (
      match op with
      | Eq | Ne -> typed (Compare (op, lhs, rhs)) Bool
      | Lt | Gt | Le | Ge ->
          reject st e (fun span ->
              Diagnostic.not_implemented span "the order of pointers is"))
  | Struct _ ->
      reject st e (fun span -> Errors.not_comparable span ~operator ty)
  | Void -> reject st e Errors.not_a_value
  | Error -> typed Invalid Bool

(* Two operands that must have one type. *)
and same_type st e ~operator lhs rhs : Typed.expr * Typed.expr * Ty.t =
  let lhs, rhs = operands st lhs rhs in
  common_type st e ~operator lhs rhs

(* If one operand alone is untyped, it takes the type of the other. *)
and operands st lhs rhs : Typed.expr * Typed.expr =
  match (lhs, rhs) with
  | Some a, Some b when is_untyped a && not (is_untyped b) ->
      let rhs = infer_present st b in
      (untyped st (context_of rhs.ty) a, rhs)
  | Some a, Some b when is_untyped b && not (is_untyped a) ->
      let lhs = infer_present st a in
      (lhs, untyped st (context_of lhs.ty) b)
  | _ ->
      let lhs = infer st lhs in
      (lhs, infer st rhs)

(* As C has it for pointers, one operand coerces to the type of the other. *)
and common_type st e ~operator (lhs : Typed.expr) (rhs : Typed.expr) =
  let coerce (value : Typed.expr) ty = typed (Coerce value) ty in
  match (lhs.ty, rhs.ty) with
  | Error, _ | _, Error -> (lhs, rhs, Ty.Error)
  | a, b when Ty.agrees a b -> (lhs, rhs, a)
  | a, b when Ty.coerces ~from:a ~into:b -> (coerce lhs b, rhs, b)
  | a, b when Ty.coerces ~from:b ~into:a -> (lhs, coerce rhs a, a)
  | a, b ->
      ignore
        (reject st e (fun span ->
             Errors.operands_differ span ~operator ~lhs:a ~rhs:b));
      (lhs, rhs, Error)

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
      | Some (_, Type_name) ->
          arguments_alone st c;
          reject st callee Errors.type_as_value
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
