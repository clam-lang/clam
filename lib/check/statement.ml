open Ast
open State

let bind (st : State.t) (token : Token.t option) slot =
  let symbol =
    Option.bind token (fun token -> Resolve.definition token st.resolved)
  in
  symbol
  |> Option.iter (fun symbol -> st.locals <- Symbols.add symbol slot st.locals);
  symbol

let assigned (st : State.t) = Option.iter (Flow.assign st.flow)

let local st ({ ty; qualifiers = { volatility; _ } } as slot : Ty.slot) v =
  let symbol = bind st (Variable.name v) slot in
  Option.iter (Flow.declare st.flow) symbol;
  let initializer_ =
    Variable.initializer_ v |> Option.map (Expression.expr st ~expected:ty)
  in
  if Option.is_some initializer_ then assigned st symbol;
  symbol
  |> Option.map (fun symbol -> { Typed.symbol; ty; volatility; initializer_ })

let report_at st node diagnostic =
  span node |> Option.iter (fun span -> report st (diagnostic span))

(* `auto x = e;`. Unlike other variables, [x] is not in scope in [e]. *)
let inferred_local st v =
  match Variable.initializer_ v with
  | None ->
      report_at st v Errors.inferred_without_initializer;
      ignore (bind st (Variable.name v) (Ty.mutable_ Error));
      None
  | Some _ as e ->
      let e = Expression.value st e in
      let ty = Ty.copied e.ty in
      bind st (Variable.name v) (Ty.mutable_ ty)
      |> Option.map (fun symbol ->
          { Typed.symbol; ty; volatility = Stable; initializer_ = Some e })

let variables st decl =
  match (Var_decl.ty decl, Var_decl.variables decl) with
  | Some written, variables ->
      let slot = variable_type st written in
      let variable v =
        local st (slot ~initializer_:(Variable.initializer_ v)) v
      in
      List.filter_map variable variables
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
  | Decl_module _ | Decl_module_type _ | Decl_using _ | Decl_error _ ->
      []

let load_variable ({ symbol; ty; volatility; _ } : Typed.local) =
  typed (Load (Expression.access (Variable symbol) volatility)) ty

let variable_condition st h
    ({ symbol; ty; initializer_; _ } as variable : Typed.local) =
  let condition =
    match (ty, initializer_) with
    | ( ( Function _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _
        | Slice _ ),
        _ ) ->
        report_at st h (fun span -> Errors.not_a_condition span ty);
        invalid
    | _, None ->
        report_at st h (fun span -> Errors.unset span (Symbol.name symbol) ty);
        invalid
    | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _
        | Nullptr | Enum _ | Error ),
        Some _ ) ->
        load_variable variable
  in
  (condition, Expression.simple_outcomes st condition)

(* With no condition written, the declared variable is the condition. *)
let header st h : Typed.header * Expression.outcomes =
  let declared =
    Cond_header.declaration h |> Option.fold ~none:[] ~some:(locals st)
  in
  let condition, outcomes =
    match (Cond_header.condition h, List.rev declared) with
    | None, last :: _ -> variable_condition st h last
    | e, _ -> Expression.condition st e
  in
  ({ declared; condition }, outcomes)

let header_opt st h =
  match h with
  | Some h -> header st h
  | None ->
      let condition, outcomes = Expression.condition st None in
      ({ declared = []; condition }, outcomes)

let compound_operator op =
  match Expression.arithmetic_operator op with
  | Some op -> op
  | None -> failwith "a compound assignment that is not arithmetic"

let compound_assignment st op ~at ~target (lhs : Expression.side) rhs :
    Typed.stmt list =
  Expression.operation st op lhs rhs ~at
  |> Option.fold ~none:[]
       ~some:(fun ({ rhs; computed_in; _ } : Expression.operation) ->
         let target_ty = lhs.value.ty in
         let compound = Some { Typed.op; at; target_ty; computed_in } in
         [ Typed.Assign { target; compound; value = rhs } ])

let assign st written target ty op ~at value : Typed.stmt list =
  match (op : assign_op) with
  | Assign ->
      let at =
        Option.and_then (fun e -> Cst.Node.span (expr_syntax e)) value
        |> Option.value ~default:at
      in
      let value = Expression.sub st ~expected:ty value in
      let value = Expression.stored target value ~at in
      [ Assign { target; compound = None; value } ]
  | Compound op ->
      let found = Expression.infer st value in
      value
      |> Option.fold ~none:[] ~some:(fun value ->
          compound_assignment st (compound_operator op) ~at ~target
            { written; value = typed (Load target) ty }
            { written = value; value = found })

(* [op=] reads its target first, and [=] does not. *)
let assign_target st op target =
  match (op : assign_op) with
  | Assign -> Expression.target st target
  | Compound _ -> Expression.changed st target

let assignment st s =
  let value = Assign_stmt.value s in
  match (Assign_stmt.target s, Assign_stmt.op s) with
  | Some written, Some op ->
      let assignment =
        match assign_target st op written with
        | Some (target, ty) ->
            assign st written target ty op ~at:(operator_span s) value
        | None ->
            ignore (Expression.sub st ~expected:Error value);
            []
      in
      assigned st (Uses.named st.resolved written);
      assignment
  | _ ->
      ignore (Expression.sub st ~expected:Error value);
      []

let return st s ~(result : Ty.t) : Typed.stmt =
  match (Return_stmt.value s, result) with
  | None, (Void | Error) -> Return None
  | ( None,
      ( Integer _ | Floating _ | Bool | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
      | Array _ | Slice _ ) ) ->
      span s
      |> Option.iter (fun span ->
          report st (Errors.return_without_value span result));
      Return None
  | Some e, Void ->
      ignore (reject st e Errors.return_with_value);
      Return None
  | ( Some e,
      ( Integer _ | Floating _ | Bool | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
      | Array _ | Slice _ | Error ) ) ->
      Return (Some (Expression.expr st ~expected:result e))

(* Those of a declaration are its own, which [locals] reports. *)
let attributes_before = function Stmt_decl _ -> [] | s -> stmt_attributes s

(* What a `break` or a `continue` can name. *)

type kind = Loop of { next : Flow.point } | Switch_

type enclosing = {
  label : Typed.label;
  name : string option;
  kind : kind;
  leave : Flow.point;
}

type context = {
  result : Ty.t;
  enclosing : enclosing list;
  next_case : Flow.point option;
}
(** The function's result, the loops and `switch`es around a statement, the
    innermost first, and the case that comes right after the statement, if one
    does. *)

let inside label ~name kind ~leave context =
  {
    context with
    enclosing = { label; name; kind; leave } :: context.enclosing;
    next_case = None;
  }

let is_named name enclosing =
  Option.equal String.equal enclosing.name (Some name)

(* What was reported is taken to go elsewhere, so that nothing after it is
   reported because of it. *)
let invalid_stmt (st : State.t) : Typed.stmt =
  Flow.stop st.flow;
  Invalid_stmt

let break_to (st : State.t) { label; leave; _ } : Typed.stmt =
  Flow.goto st.flow leave;
  Break label

let break st context s : Typed.stmt =
  match (Break_stmt.label s, context.enclosing) with
  | None, innermost :: _ -> break_to st innermost
  | None, [] ->
      report_at st s Errors.nothing_to_leave;
      invalid_stmt st
  | Some token, enclosing -> (
      match Token.name token with
      | None -> invalid_stmt st
      | Some name -> (
          match List.find_opt (is_named name) enclosing with
          | Some enclosing -> break_to st enclosing
          | None ->
              report st (Errors.no_such_label token.span name);
              invalid_stmt st))

let continue_to (st : State.t) label next : Typed.stmt =
  Flow.goto st.flow next;
  Continue label

(* The innermost loop. *)
let loop_of enclosing =
  enclosing
  |> List.find_map (fun { label; kind; _ } ->
      match kind with Loop { next } -> Some (label, next) | Switch_ -> None)

let continue st context s : Typed.stmt =
  match Continue_stmt.label s with
  | None -> (
      match loop_of context.enclosing with
      | Some (label, next) -> continue_to st label next
      | None ->
          report_at st s Errors.nothing_to_continue;
          invalid_stmt st)
  | Some token -> (
      match Token.name token with
      | None -> invalid_stmt st
      | Some name -> (
          match List.find_opt (is_named name) context.enclosing with
          | Some { label; kind = Loop { next }; _ } -> continue_to st label next
          | Some { kind = Switch_; _ } ->
              report st (Errors.continue_of_switch token.span name);
              invalid_stmt st
          | None ->
              report st (Errors.no_such_label token.span name);
              invalid_stmt st))

(* What a `switch` is on *)

let qualifiers_of (st : State.t) symbol =
  Symbols.find_opt symbol st.locals
  |> Option.map (fun ({ qualifiers; _ } : Ty.slot) -> qualifiers)

(* As in [header], with no expression the declared variable is the operand. *)
let selection st h : Typed.local list * Cases.operand =
  let declared =
    Cond_header.declaration h |> Option.fold ~none:[] ~some:(locals st)
  in
  let operand : Cases.operand =
    match (Cond_header.condition h, List.rev declared) with
    | None, ({ symbol; initializer_ = Some _; _ } as variable) :: _ ->
        { value = load_variable variable; qualifiers = qualifiers_of st symbol }
    | None, { symbol; ty; initializer_ = None; _ } :: _ ->
        report_at st h (fun span -> Errors.unset span (Symbol.name symbol) ty);
        { value = invalid; qualifiers = None }
    | e, _ ->
        let value, qualifiers = Expression.selection st e in
        { value; qualifiers }
  in
  (declared, operand)

let switchable st h ({ value; _ } as operand : Cases.operand) : Cases.operand =
  match value.ty with
  | Integer _ | Bool ->
      let value =
        span h
        |> Option.fold ~none:invalid ~some:(fun at ->
            Expression.promote value ~at)
      in
      { operand with value }
  | Enum _ | Enum_union _ | Error -> operand
  | ( Floating _ | Void | Pointer _ | Optional _ | Nullptr | Function _
    | Struct _ | Union _ | Abstract _ | Array _ | Slice _ ) as ty ->
      report_at st h (fun span -> Errors.not_switchable span ty);
      { operand with value = invalid }

(* The end of a clause leads to the next one, so `[[fallthrough]];` only says
   that it is meant. *)
let attribute_declaration st context decl : Typed.stmt list =
  let meaning, diagnostics = Interface.Annotation.declaration decl in
  List.iter (report st) diagnostics;
  match (meaning, context.next_case) with
  | Nothing, _ -> []
  | Fallthrough _, Some next ->
      Flow.goto st.flow next;
      []
  | Fallthrough span, None ->
      report st (Interface.Annotation.misplaced_fallthrough span);
      [ invalid_stmt st ]

(* Control comes to a clause from the end of the one before it, or from a
   `[[fallthrough]];` in it, which goes to [entry]. *)
let fall_into (st : State.t) entry cases written =
  let is_unmarked = Flow.is_reachable st.flow in
  Flow.arrive st.flow entry;
  let report_here diagnostic =
    Case_clause.labels written |> List.find_map span
    |> Option.iter (fun span -> report st (diagnostic span))
  in
  if Flow.is_reachable st.flow && List.exists Cases.binds cases then
    report_here Errors.falls_into_binding
  else if is_unmarked then report_here Errors.falls_through

(* Statements *)

let for_item st : for_item -> Typed.stmt list = function
  | Item_expr e -> [ Expr (Expression.infer st (Some e)) ]
  | Item_assign s -> assignment st s

let rec stmt st context s : Typed.stmt list = named_stmt st context ~name:None s

(* [name] is the label written before it, which only a loop or a `switch` can
   have. *)
and named_stmt st context ~name s : Typed.stmt list =
  List.iter (report st) (Interface.Annotation.attributes (attributes_before s));
  match s with
  | Stmt_decl (Decl_attr decl) -> attribute_declaration st context decl
  | Stmt_decl decl -> List.map (fun l -> Typed.Local l) (locals st decl)
  | Stmt_block b -> [ Block (stmts st context (Block.stmts b)) ]
  | Stmt_return s ->
      let return = return st s ~result:context.result in
      Flow.stop st.flow;
      [ return ]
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
  (* [Resolve] has reported `defer`. *)
  | Stmt_defer _ | Stmt_error _ -> [ invalid_stmt st ]
  | Stmt_empty _ -> []

and stmt_opt st context s = Option.fold ~none:[] ~some:(stmt st context) s

and stmts st context = function
  | [] -> []
  | [ last ] -> stmt st context last
  | s :: rest ->
      let first = stmt st { context with next_case = None } s in
      first @ stmts st context rest

and if_ st context s : Typed.stmt =
  let header, { Expression.holds; fails } = header_opt st (If_stmt.header s) in
  let after = Flow.point st.flow in
  Flow.go_on st.flow holds;
  let then_ = stmt_opt st context (If_stmt.then_ s) in
  Flow.goto st.flow after;
  Flow.go_on st.flow fails;
  let else_ = stmt_opt st context (If_stmt.else_ s) in
  Flow.arrive st.flow after;
  If { header; then_; else_ }

and while_ st context ~name s : Typed.stmt =
  in_loop st context ~name s @@ fun label ~next:_ ~leave context ->
  let header, outcomes = header_opt st (While_stmt.header s) in
  loop_while st leave header.condition outcomes;
  let body = stmt_opt st context (While_stmt.body s) in
  Flow.stop st.flow;
  Typed.While { label; header; body }

and do_ st context ~name s : Typed.stmt =
  in_loop st context ~name s @@ fun label ~next ~leave context ->
  let body = stmt_opt st context (Do_stmt.body s) in
  Flow.arrive st.flow next;
  let { Typed.condition; _ }, outcomes = header_opt st (Do_stmt.header s) in
  loop_while st leave condition outcomes;
  Flow.stop st.flow;
  Typed.Do { label; body; condition }

and for_ st context ~name s : Typed.stmt =
  let init : Typed.stmt list =
    match For_stmt.init s with
    | Some (For_declaration decl) ->
        List.map (fun l -> Typed.Local l) (locals st decl)
    | Some (For_items items) -> List.concat_map (for_item st) items
    | Some For_nothing | None -> []
  in
  in_loop st context ~name s @@ fun label ~next ~leave context ->
  let condition =
    For_stmt.condition s
    |> Option.map (fun e ->
        let condition, outcomes = Expression.condition st (Some e) in
        loop_while st leave condition outcomes;
        condition)
  in
  let body = stmt_opt st context (For_stmt.body s) in
  Flow.arrive st.flow next;
  let step = List.concat_map (for_item st) (For_stmt.step s) in
  Flow.stop st.flow;
  Typed.For { label; init; condition; step; body }

(* What a loop does on each iteration. What it assigns to may have been assigned
   to when an iteration starts. [check] ends where control goes back to the
   start. *)
and in_loop : 'k. State.t -> context -> name:string option -> 'k node -> _ =
 fun st context ~name s check ->
  let label = new_label st in
  let next = Flow.point st.flow and leave = Flow.point st.flow in
  Flow.forget st.flow (Uses.assigned st.resolved (syntax s));
  let loop =
    check label ~next ~leave (inside label ~name (Loop { next }) ~leave context)
  in
  Flow.arrive st.flow leave;
  loop

(* The loop is left where the condition fails, and goes on where it holds. *)
and loop_while (st : State.t) leave condition
    ({ holds; fails } : Expression.outcomes) =
  if not (Constant.is_true condition) then (
    Flow.go_on st.flow fails;
    Flow.goto st.flow leave);
  Flow.go_on st.flow holds

and switch st context ~name s : Typed.stmt =
  let label = new_label st in
  let clauses = Switch_stmt.clauses s in
  let header, operand, otherwise_at =
    match Switch_stmt.header s with
    | None ->
        let none : Cases.operand = { value = invalid; qualifiers = None } in
        ({ Typed.declared = []; condition = invalid }, none, None)
    | Some h ->
        let declared, operand = selection st h in
        let operand = switchable st h operand in
        ({ declared; condition = operand.value }, operand, span h)
  in
  let start = Flow.here st.flow in
  let leave = Flow.point st.flow in
  let read clause =
    List.map (Cases.read st operand) (Case_clause.labels clause)
  in
  let cases = List.map read clauses in
  let otherwise =
    match otherwise_at with
    | None -> Typed.Nothing
    | Some at -> Cases.otherwise st operand ~at (List.concat cases)
  in
  let cases = List.map (List.filter_map Fun.id) cases in
  Cases.report_repeated st (List.concat cases);
  let context = inside label ~name Switch_ ~leave context in
  Flow.stop st.flow;
  let clauses =
    in_clauses st context operand ~start ~entry:(Flow.point st.flow)
      (List.combine cases clauses)
  in
  Flow.goto st.flow leave;
  (match otherwise with
  | Nothing when not (List.exists Cases.is_default (List.concat cases)) ->
      Flow.go_on st.flow start
  | Nothing | Impossible _ -> ());
  Flow.arrive st.flow leave;
  Switch { label; header; clauses; otherwise }

(* [entry] is where a `[[fallthrough]];` in the clause before goes. *)
and in_clauses st context operand ~start ~entry = function
  | [] -> []
  | (cases, written) :: rest ->
      let next = Flow.point st.flow in
      let next_case = if List.is_empty rest then None else Some next in
      fall_into st entry cases written;
      let clause =
        clause st { context with next_case } operand ~start cases written
      in
      clause :: in_clauses st context operand ~start ~entry:next rest

and clause st context operand ~start cases written : Typed.clause =
  Flow.go_on st.flow (Flow.either (Flow.here st.flow) start);
  let bound =
    Cases.bound st operand cases
    |> List.filter_map (fun ({ token; ty; case; by } : Cases.bound) ->
        bind st (Some token) (Ty.mutable_ ty)
        |> Option.map (fun symbol -> { Typed.symbol; case; ty; by }))
  in
  let body = stmts st context (Case_clause.body written) in
  {
    cases = List.map (fun ({ case; _ } : Cases.t) -> case) cases;
    bound = (match bound with [ bound ] -> Some bound | _ -> None);
    body;
  }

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
  stmts st { result; enclosing = []; next_case = None } (Block.stmts block)
