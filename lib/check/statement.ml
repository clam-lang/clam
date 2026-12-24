open Ast
open State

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

let report_at st node diagnostic =
  span node |> Option.iter (fun span -> report st (diagnostic span))

(* `auto x = e;`. Unlike other variables, [x] is not in scope in [e]. *)
let inferred_local st v =
  match Variable.initializer_ v with
  | None ->
      report_at st v Errors.inferred_without_initializer;
      ignore (bind st (Variable.name v) Error);
      None
  | Some _ as e ->
      let e = Expression.value st e in
      bind st (Variable.name v) e.ty
      |> Option.map (fun symbol ->
          { Typed.symbol; ty = e.ty; initializer_ = Some e })

let variables st decl =
  match (Var_decl.ty decl, Var_decl.variables decl) with
  | Some written, variables ->
      let ty = value_type st written in
      List.filter_map (local st ty) variables
  | None, variables ->
      (match variables with
      | _ :: second :: _ -> report_at st second Errors.inferred_several
      | [] | [ _ ] -> ());
      List.filter_map (inferred_local st) variables

let local_type st decl =
  List.iter (report st)
    (Interface.Annotation.attributes (Type_def.attributes decl));
  match
    ( Option.bind (Type_def.name decl) (fun token ->
          Resolve.definition token st.resolved),
      Type_def.ty decl )
  with
  | Some symbol, Some written -> define_type st symbol written
  | _ -> ()

let locals st = function
  | Decl_var decl ->
      List.iter (report st)
        (Interface.Annotation.attributes (Var_decl.attributes decl));
      List.iter (report st)
        (Interface.Annotation.alignas (Var_decl.alignas decl));
      variables st decl
  | Decl_type decl ->
      local_type st decl;
      []
  | Decl_fn _ | Decl_static_assert _ | Decl_macro _ | Decl_attr _
  | Decl_module _ | Decl_module_type _ | Decl_error _ ->
      []

let variable_condition st h ({ symbol; ty; _ } : Typed.local) =
  match ty with
  | Struct _ ->
      report_at st h (fun span -> Errors.not_a_condition span ty);
      invalid
  | Int | Bool | Void | Pointer _ | Optional _ | Nullptr | Error ->
      typed (Load (Variable symbol)) ty

(* With no condition written, the declared variable is the condition. *)
let header st h : Typed.header =
  let declared =
    Cond_header.declaration h |> Option.fold ~none:[] ~some:(locals st)
  in
  let condition =
    match (Cond_header.condition h, List.rev declared) with
    | None, last :: _ -> variable_condition st h last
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
        Expression.arithmetic st written (Load target) ty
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
  | None, (Int | Bool | Pointer _ | Optional _ | Nullptr | Struct _) ->
      span s
      |> Option.iter (fun span ->
          report st (Errors.return_without_value span result));
      Return None
  | Some e, Void ->
      ignore (reject st e Errors.return_with_value);
      Return None
  | Some e, (Int | Bool | Pointer _ | Optional _ | Nullptr | Struct _ | Error)
    ->
      Return (Some (Expression.expr st ~expected:result e))

(* Those of a declaration are its own, which [locals] reports. *)
let attributes_before = function Stmt_decl _ -> [] | s -> stmt_attributes s

(* What a `break` or a `continue` can name. *)

type kind = Loop | Switch_
type enclosing = { label : Typed.label; name : string option; kind : kind }

type context = { result : Ty.t; enclosing : enclosing list }
(** The function's result, and the loops and `switch`es around a statement, the
    innermost first. *)

let inside label ~name kind context =
  { context with enclosing = { label; name; kind } :: context.enclosing }

let is_named name enclosing =
  Option.equal String.equal enclosing.name (Some name)

let is_loop enclosing =
  match enclosing.kind with Loop -> true | Switch_ -> false

let break st context s : Typed.stmt =
  match (Break_stmt.label s, context.enclosing) with
  | None, { label; _ } :: _ -> Break label
  | None, [] ->
      report_at st s Errors.nothing_to_leave;
      Invalid_stmt
  | Some token, enclosing -> (
      match Token.name token with
      | None -> Invalid_stmt
      | Some name -> (
          match List.find_opt (is_named name) enclosing with
          | Some { label; _ } -> Break label
          | None ->
              report st (Errors.no_such_label token.span name);
              Invalid_stmt))

let continue st context s : Typed.stmt =
  match Continue_stmt.label s with
  | None -> (
      match List.find_opt is_loop context.enclosing with
      | Some { label; _ } -> Continue label
      | None ->
          report_at st s Errors.nothing_to_continue;
          Invalid_stmt)
  | Some token -> (
      match Token.name token with
      | None -> Invalid_stmt
      | Some name -> (
          match List.find_opt (is_named name) context.enclosing with
          | Some { label; kind = Loop; _ } -> Continue label
          | Some { kind = Switch_; _ } ->
              report st (Errors.continue_of_switch token.span name);
              Invalid_stmt
          | None ->
              report st (Errors.no_such_label token.span name);
              Invalid_stmt))

(* The labels of a `switch` *)

type written_case = { case : Typed.case; span : Source.Span.t }

let case_value st ~ty e =
  let value = Expression.expr st ~expected:ty e in
  match Constant.eval value with
  | Ok value -> Some (Typed.Value value)
  | Error error ->
      Cst.Node.span (expr_syntax e)
      |> Option.and_then (fun span -> Errors.case_not_constant span error)
      |> Option.iter (report st);
      None

let written_case st ~ty label =
  List.iter (report st)
    (Interface.Annotation.attributes (Case_label.attributes label));
  let case =
    match Case_label.case label with
    | None -> None
    | Some Default -> Some Typed.Default
    | Some (Case e) -> case_value st ~ty e
  in
  match (case, span label) with
  | Some case, Some span -> Some { case; span }
  | _ -> None

(* Report the labels that repeat an earlier one. *)
let report_repeated st cases =
  let check earlier { case; span } =
    match List.find_opt (fun other -> other.case = case) earlier with
    | Some { span = first; _ } ->
        report st
          (match case with
          | Value _ -> Errors.case_twice span ~earlier:first
          | Default -> Errors.default_twice span ~earlier:first);
        earlier
    | None -> { case; span } :: earlier
  in
  ignore (List.fold ~init:[] check cases)

(* The body of a clause without the `fallthrough;` that ends it. *)
let split_ending ~is_last body =
  match List.rev body with
  | Stmt_fallthrough _ :: rest when not is_last ->
      (List.rev rest, Typed.Falls_through)
  | _ -> (body, Typed.Leaves)

(* Statements *)

let rec stmt st context s : Typed.stmt list = named_stmt st context ~name:None s

(* [name] is the label written before it, which only a loop or a `switch` can
   have. *)
and named_stmt st context ~name s : Typed.stmt list =
  List.iter (report st) (Interface.Annotation.attributes (attributes_before s));
  match s with
  | Stmt_decl decl -> List.map (fun l -> Typed.Local l) (locals st decl)
  | Stmt_block b -> [ Block (stmts st context (Block.stmts b)) ]
  | Stmt_return s -> [ return st s ~result:context.result ]
  | Stmt_expr s -> [ Expr (Expression.infer st (Expr_stmt.expr s)) ]
  | Stmt_assign s -> assignment st s
  | Stmt_if s -> [ if_ st context s ]
  | Stmt_while s -> [ while_ st context ~name s ]
  | Stmt_do s -> [ do_ st context ~name s ]
  | Stmt_for s -> [ for_ st context ~name s ]
  | Stmt_switch s -> [ switch st context ~name s ]
  | Stmt_break s -> [ break st context s ]
  | Stmt_continue s -> [ continue st context s ]
  | Stmt_labeled s ->
      let name = Option.bind (Labeled_stmt.label s) Token.name in
      Labeled_stmt.body s
      |> Option.fold ~none:[] ~some:(named_stmt st context ~name)
  | Stmt_fallthrough s ->
      report_at st s Errors.misplaced_fallthrough;
      [ Invalid_stmt ]
  (* [Resolve] has reported `defer`. *)
  | Stmt_defer _ | Stmt_error _ -> [ Invalid_stmt ]
  | Stmt_empty _ -> []

and stmt_opt st context s = Option.fold ~none:[] ~some:(stmt st context) s
and stmts st context list = List.concat_map (stmt st context) list

and if_ st context s : Typed.stmt =
  let header = header_opt st (If_stmt.header s) in
  let then_ = stmt_opt st context (If_stmt.then_ s) in
  let else_ = stmt_opt st context (If_stmt.else_ s) in
  If { header; then_; else_ }

and while_ st context ~name s : Typed.stmt =
  let label = new_label st in
  let header = header_opt st (While_stmt.header s) in
  let body =
    stmt_opt st (inside label ~name Loop context) (While_stmt.body s)
  in
  While { label; header; body }

and do_ st context ~name s : Typed.stmt =
  let label = new_label st in
  let body = stmt_opt st (inside label ~name Loop context) (Do_stmt.body s) in
  let { Typed.condition; _ } = header_opt st (Do_stmt.header s) in
  Do { label; body; condition }

and for_ st context ~name s : Typed.stmt =
  let label = new_label st in
  let init : Typed.stmt list =
    match For_stmt.init s with
    | Some (For_declaration decl) ->
        List.map (fun l -> Typed.Local l) (locals st decl)
    | Some (For_expr e) -> [ Expr (Expression.infer st (Some e)) ]
    | Some (For_assign s) -> assignment st s
    | Some For_nothing | None -> []
  in
  let condition =
    For_stmt.condition s
    |> Option.map (fun e -> Expression.condition st (Some e))
  in
  let step : Typed.stmt list =
    match For_stmt.step s with
    | Some (Step_expr e) -> [ Expr (Expression.infer st (Some e)) ]
    | Some (Step_assign s) -> assignment st s
    | None -> []
  in
  let body = stmt_opt st (inside label ~name Loop context) (For_stmt.body s) in
  For { label; init; condition; step; body }

(* The enum unions that a `switch` can also be on are to come. *)
and switchable st h (header : Typed.header) : Typed.header =
  match header.condition.ty with
  | Int | Bool | Error -> header
  | (Void | Pointer _ | Optional _ | Nullptr | Struct _) as ty ->
      h
      |> Option.iter (fun h ->
          report_at st h (fun span -> Errors.not_switchable span ty));
      { header with condition = invalid }

and switch st context ~name s : Typed.stmt =
  let label = new_label st in
  let header =
    header_opt st (Switch_stmt.header s) |> switchable st (Switch_stmt.header s)
  in
  let clauses = Switch_stmt.clauses s in
  let cases =
    clauses
    |> List.map (fun clause ->
        Case_clause.labels clause
        |> List.filter_map (written_case st ~ty:header.condition.ty))
  in
  report_repeated st (List.concat cases);
  let context = inside label ~name Switch_ context in
  let last = List.length clauses - 1 in
  let clause i written clause : Typed.clause =
    let body, ending =
      split_ending ~is_last:(i = last) (Case_clause.body clause)
    in
    let cases = List.map (fun { case; _ } -> case) written in
    { cases; body = stmts st context body; ending }
  in
  let clauses =
    List.mapi (fun i (a, b) -> clause i a b) (List.combine cases clauses)
  in
  Switch { label; header; clauses }

(* Names of labels *)

let labeled node =
  match Ast.stmt node with
  | Some (Stmt_labeled s) -> Labeled_stmt.label s
  | _ -> None

(* As in C23, a label is used once in a function. *)
let report_repeated_labels st block =
  let check earlier (token : Token.t) =
    match Token.name token with
    | None -> earlier
    | Some name ->
        String.Map.find_opt name earlier
        |> Option.iter (fun earlier ->
            report st (Errors.label_twice token.span name ~earlier));
        String.Map.add name token.span earlier
  in
  Ast.find_all labeled (syntax block)
  |> List.fold ~init:String.Map.empty check
  |> ignore

let body st ~result block =
  report_repeated_labels st block;
  stmts st { result; enclosing = [] } (Block.stmts block)
