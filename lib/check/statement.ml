open Ast
open State

let declared_type st decl =
  match Var_decl.ty decl with
  | None -> Ty.Error
  | Some written ->
      let ty, diagnostics = Interface.Type_syntax.value written in
      List.iter (report st) diagnostics;
      ty

let bind (st : State.t) (token : Token.t option) ty =
  let symbol =
    Option.bind token (fun token -> Resolve.definition token st.resolved)
  in
  symbol
  |> Option.iter (fun symbol -> st.locals <- Symbols.add symbol ty st.locals);
  symbol

let local st ty v =
  let symbol = bind st (Variable.name v) ty in
  let initializer_ =
    Variable.initializer_ v |> Option.map (Expression.expr st ~expected:ty)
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
    | e, _ -> Expression.condition st e
  in
  { declared; condition }

let header_opt st h =
  Option.fold
    ~none:{ Typed.declared = []; condition = invalid }
    ~some:(header st) h

let compound_operator op =
  match Expression.arithmetic_operator op with
  | Some op -> op
  | None -> failwith "a compound assignment that is not arithmetic"

let assign st written target ty op value : Typed.stmt list =
  match (op : assign_op) with
  | Assign ->
      [
        Assign
          { target; op = None; value = Expression.sub st ~expected:ty value };
      ]
  | Compound op ->
      let ({ ty; _ } : Typed.expr) =
        Expression.arithmetic st written (Variable target) ty
      in
      let value = Expression.sub st ~expected:ty value in
      [ Assign { target; op = Some (compound_operator op); value } ]

let assignment st s =
  let written = Assign_stmt.target s in
  let value = Assign_stmt.value s in
  match
    (written, Option.and_then (Expression.target st) written, Assign_stmt.op s)
  with
  | Some written, Some (target, ty), Some op ->
      assign st written target ty op value
  | _ ->
      ignore (Expression.sub st ~expected:Error value);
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
  | Some e, (Int | Bool | Error) ->
      Return (Some (Expression.expr st ~expected:result e))

(* Those of a declaration are its own, which [locals] reports. *)
let attributes_before = function Stmt_decl _ -> [] | s -> stmt_attributes s

let rec stmt st ~result s : Typed.stmt list =
  List.iter (report st) (Interface.Annotation.attributes (attributes_before s));
  match s with
  | Stmt_decl decl -> List.map (fun l -> Typed.Local l) (locals st decl)
  | Stmt_block b -> [ Block (stmts st ~result (Block.stmts b)) ]
  | Stmt_return s -> [ return st s ~result ]
  | Stmt_expr s -> [ Expr (Expression.infer st (Expr_stmt.expr s)) ]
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

let body st ~result block = stmts st ~result (Block.stmts block)
