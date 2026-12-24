open Ast
module Diagnostic = Source.Diagnostic
module Symbols = Symbol.Map

type state = {
  resolved : Resolve.t;
  values : Interface.t;
  mutable locals : Ty.t Symbols.t;  (** of every function checked so far *)
  mutable diagnostics : Diagnostic.t list;  (** the last one first *)
}

let report st diagnostic = st.diagnostics <- diagnostic :: st.diagnostics
let invalid : Typed.expr = { desc = Invalid; ty = Error }
let typed desc ty : Typed.expr = { desc; ty }

(* Report about an expression, and give what stands for it. A node with no
   token is a missing one, which the parser has reported. *)
let reject st e diagnostic =
  Cst.Node.span (expr_syntax e)
  |> Option.iter (fun span -> report st (diagnostic span));
  invalid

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
let kind_of st symbol =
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

let symbol_of_path st p =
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
  else require st e ~expected (infer st e)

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
and infer st e =
  if is_untyped e then untyped st Not_required e
  else
    match e with
    | Expr_lit l -> typed_literal st e l
    | Expr_path p -> path st e p
    | Expr_paren p -> infer_opt st (Expr_paren.inner p)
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

and infer_opt st e = Option.fold ~none:invalid ~some:(infer st) e

and typed_literal st e l =
  match literal l with
  | Boolean b -> typed (Bool b) Bool
  | Number value -> number st e Not_required value
  | Unsupported ->
      reject st e (fun span ->
          Diagnostic.not_implemented span "this kind of literal is")

(* Something used as true or false. *)
and condition st e =
  let value = infer_opt st e in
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
      prefix_arithmetic st e p ~operand:(infer_opt st)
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
        let rhs = infer st b in
        (untyped st (context_beside rhs.ty) a, rhs)
    | Some a, Some b when is_untyped b && not (is_untyped a) ->
        let lhs = infer st a in
        (lhs, untyped st (context_beside lhs.ty) b)
    | _ ->
        let lhs = infer_opt st lhs in
        (lhs, infer_opt st rhs)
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

(* Statements *)

let declared_type st decl =
  match Var_decl.ty decl with
  | None -> Ty.Error
  | Some written ->
      let ty, diagnostics = Interface.Type_syntax.value written in
      List.iter (report st) diagnostics;
      ty

let bind st (token : Token.t option) ty =
  let symbol =
    Option.bind token (fun token -> Resolve.definition token st.resolved)
  in
  symbol
  |> Option.iter (fun symbol -> st.locals <- Symbols.add symbol ty st.locals);
  symbol

let local st ty v =
  let symbol = bind st (Variable.name v) ty in
  let initializer_ =
    Variable.initializer_ v |> Option.map (expr st ~expected:ty)
  in
  symbol |> Option.map (fun symbol -> { Typed.symbol; ty; initializer_ })

let locals st = function
  | Decl_var decl ->
      List.iter (report st)
        (Interface.Annotation.attributes (Var_decl.attributes decl));
      List.iter (report st)
        (Interface.Annotation.alignas (Var_decl.alignas decl));
      let ty = declared_type st decl in
      List.filter_map (local st ty) (Var_decl.variables decl)
  | Decl_type _ | Decl_fn _ | Decl_static_assert _ | Decl_macro _ | Decl_attr _
  | Decl_module _ | Decl_module_type _ | Decl_error _ ->
      []

let variable_condition ({ symbol; ty; _ } : Typed.local) =
  typed (Variable symbol) ty

(* With no condition written, the declared variable is the condition. *)
let header st h : Typed.header =
  let declared =
    Cond_header.declaration h |> Option.fold ~none:[] ~some:(locals st)
  in
  let condition =
    match (Cond_header.condition h, List.rev declared) with
    | None, last :: _ -> variable_condition last
    | e, _ -> condition st e
  in
  { declared; condition }

let header_opt st h =
  Option.fold
    ~none:{ Typed.declared = []; condition = invalid }
    ~some:(header st) h

let compound_operator op =
  match classify op with
  | Arithmetic op -> op
  | Comparison _ | Logical_and | Logical_or ->
      failwith "a compound assignment that is not arithmetic"

let assign st written target ty op value : Typed.stmt list =
  match (op : assign_op) with
  | Assign ->
      [ Assign { target; op = None; value = sub st ~expected:ty value } ]
  | Compound op ->
      let ({ ty; _ } : Typed.expr) =
        arithmetic st written (Variable target) ty
      in
      let value = sub st ~expected:ty value in
      [ Assign { target; op = Some (compound_operator op); value } ]

let assignment st s =
  let written = Assign_stmt.target s in
  let value = Assign_stmt.value s in
  match (written, Option.and_then (target st) written, Assign_stmt.op s) with
  | Some written, Some (target, ty), Some op ->
      assign st written target ty op value
  | _ ->
      ignore (sub st ~expected:Error value);
      []

let return st s ~(result : Ty.t) : Typed.stmt =
  match (Return_stmt.value s, result) with
  | None, (Void | Error) -> Return None
  | None, (Int | Bool) ->
      span s
      |> Option.iter (fun span ->
          report st (Errors.return_without_value span result));
      Return None
  | Some e, Void ->
      ignore (reject st e Errors.return_with_value);
      Return None
  | Some e, (Int | Bool | Error) -> Return (Some (expr st ~expected:result e))

(* Those of a declaration are its own, which [locals] reports. *)
let attributes_before = function Stmt_decl _ -> [] | s -> stmt_attributes s

let rec stmt st ~result s : Typed.stmt list =
  List.iter (report st) (Interface.Annotation.attributes (attributes_before s));
  match s with
  | Stmt_decl decl -> List.map (fun l -> Typed.Local l) (locals st decl)
  | Stmt_block b -> [ Block (stmts st ~result (Block.stmts b)) ]
  | Stmt_return s -> [ return st s ~result ]
  | Stmt_expr s -> [ Expr (infer_opt st (Expr_stmt.expr s)) ]
  | Stmt_assign s -> assignment st s
  | Stmt_if s ->
      let header = header_opt st (If_stmt.header s) in
      let then_ = stmt_opt st ~result (If_stmt.then_ s) in
      let else_ = stmt_opt st ~result (If_stmt.else_ s) in
      [ If { header; then_; else_ } ]
  | Stmt_while s ->
      let header = header_opt st (While_stmt.header s) in
      [ While { header; body = stmt_opt st ~result (While_stmt.body s) } ]
  (* [Resolve] has reported these. *)
  | Stmt_switch _ | Stmt_do _ | Stmt_for _ | Stmt_break _ | Stmt_continue _
  | Stmt_defer _ | Stmt_fallthrough _ | Stmt_labeled _ | Stmt_error _ ->
      [ Invalid_stmt ]
  | Stmt_empty _ -> []

and stmt_opt st ~result s = Option.fold ~none:[] ~some:(stmt st ~result) s
and stmts st ~result list = List.concat_map (stmt st ~result) list

(* Declarations *)

let param st p ty : Typed.param = { symbol = bind st (Param.name p) ty; ty }

(* The symbol and type [Interface] gave a function at the module's top level.
   [None] when its declaration has been reported. *)
let top_level st module_ (token : Token.t option) =
  match Option.bind token Token.name with
  | None -> None
  | Some name -> (
      match Modules.find name module_ with
      | Some (Known { symbol; _ }) ->
          Symbols.find_opt symbol st.values
          |> Option.map (fun (value : Interface.value) -> (symbol, value.kind))
      | Some Unknown | None -> None)

let closing_brace body =
  match List.rev (Cst.Node.tokens (syntax body)) with
  | { token = { kind = RBrace; span; _ }; _ } :: _ -> Some span
  | _ -> None

(* What follows the end of a function's body, when it can be reached. *)
let ending st name ~(result : Ty.t) body : Typed.stmt list =
  match result with
  | Void | Error -> []
  | Int when String.equal name "main" ->
      [ Return (Some (typed (Int 0) result)) ]
  | Int | Bool ->
      closing_brace body
      |> Option.iter (fun span ->
          report st (Errors.end_without_return span result));
      []

let body st symbol ~result block =
  let body = stmts st ~result (Block.stmts block) in
  match Flow.after body with
  | Unreachable -> body
  | Reachable -> body @ ending st (Symbol.name symbol) ~result block

let function_ st module_ decl : Typed.fn option =
  match (Fn_decl.body decl, top_level st module_ (Fn_decl.name decl)) with
  | Some block, Some (symbol, Function { params; result })
    when List.compare_lengths params (Fn_decl.params decl) = 0 ->
      let params = List.map2 (param st) (Fn_decl.params decl) params in
      Some { symbol; params; result; body = body st symbol ~result block }
  | _ -> None

let zero (ty : Ty.t) : Typed.constant =
  match ty with Bool -> Bool_value false | Int | Void | Error -> Int_value 0

let constant st e value =
  match Constant.eval value with
  | Ok constant -> Some constant
  | Error error ->
      Cst.Node.span (expr_syntax e)
      |> Option.and_then (fun span -> Errors.not_constant span error)
      |> Option.iter (report st);
      None

(* As in C, a module's variable with no initializer is zero. *)
let variable st module_ v : Typed.variable option =
  match top_level st module_ (Variable.name v) with
  | Some (symbol, Variable ty) ->
      Option.fold
        ~none:(Some (zero ty))
        ~some:(fun e -> constant st e (expr st ~expected:ty e))
        (Variable.initializer_ v)
      |> Option.map (fun value -> { Typed.symbol; value })
  | Some (_, Function _) | None -> None

let is_extern (token : Token.t) =
  match token.kind with Extern -> true | _ -> false

let variables st module_ decl =
  if List.exists is_extern (Var_decl.specifiers decl) then []
  else List.filter_map (variable st module_) (Var_decl.variables decl)

let run module_ ~resolved ~values file =
  let st = { resolved; values; locals = Symbols.empty; diagnostics = [] } in
  let decls = File.decls file in
  let variables =
    decls
    |> List.concat_map (function
      | Decl_var decl -> variables st module_ decl
      | _ -> [])
  in
  let functions =
    decls
    |> List.filter_map (function
      | Decl_fn decl -> function_ st module_ decl
      | _ -> None)
  in
  ({ Typed.functions; variables }, List.rev st.diagnostics)
