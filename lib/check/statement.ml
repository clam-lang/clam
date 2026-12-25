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

let local st ({ ty; _ } as slot : Ty.slot) v =
  let symbol = bind st (Variable.name v) slot in
  Option.iter (Flow.declare st.flow) symbol;
  let initializer_ =
    Variable.initializer_ v |> Option.map (Expression.expr st ~expected:ty)
  in
  if Option.is_some initializer_ then assigned st symbol;
  symbol |> Option.map (fun symbol -> { Typed.symbol; ty; initializer_ })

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
      |> Option.map (fun symbol -> { Typed.symbol; ty; initializer_ = Some e })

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
  | Decl_module _ | Decl_module_type _ | Decl_error _ ->
      []

let variable_condition st h ({ symbol; ty; initializer_ } : Typed.local) =
  let condition =
    match (ty, initializer_) with
    | (Function _ | Struct _ | Abstract _ | Array _ | Slice _), _ ->
        report_at st h (fun span -> Errors.not_a_condition span ty);
        invalid
    | _, None ->
        report_at st h (fun span -> Errors.unset span (Symbol.name symbol) ty);
        invalid
    | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _
        | Nullptr | Enum _ | Error ),
        Some _ ) ->
        typed (Load (Variable symbol)) ty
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

let assign st written target ty op ~at value : Typed.stmt list =
  match (op : assign_op) with
  | Assign ->
      let value = Expression.sub st ~expected:ty value in
      [ Assign { target; compound = None; value } ]
  | Compound op ->
      let op = compound_operator op in
      let ({ ty; _ } : Typed.expr) =
        Expression.arithmetic st written
          ~on:(Expression.operands_of op)
          (Load target) ty
      in
      let value = Expression.sub st ~expected:ty value in
      let compound = Some { Typed.op; at } in
      [ Assign { target; compound; value } ]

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
      | Function _ | Enum _ | Struct _ | Abstract _ | Array _ | Slice _ ) ) ->
      span s
      |> Option.iter (fun span ->
          report st (Errors.return_without_value span result));
      Return None
  | Some e, Void ->
      ignore (reject st e Errors.return_with_value);
      Return None
  | ( Some e,
      ( Integer _ | Floating _ | Bool | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Struct _ | Abstract _ | Array _ | Slice _ | Error
        ) ) ->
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

type context = { result : Ty.t; enclosing : enclosing list }
(** The function's result, and the loops and `switch`es around a statement, the
    innermost first. *)

let inside label ~name kind ~leave context =
  { context with enclosing = { label; name; kind; leave } :: context.enclosing }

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

(* The enumerators that no case is for, by the first name of each value. *)
let missing_enumerators st enum cases =
  let is_covered covered value = List.exists (Z.equal value) covered in
  let values =
    cases
    |> List.filter_map (fun { case; _ } ->
        match case with
        | Typed.Value (Int_value { value; _ }) -> Some value
        | Value _ | Default -> None)
  in
  let check (covered, missing) ({ name; value } : Ty.enumerator) =
    if is_covered covered value then (covered, missing)
    else (value :: covered, name :: missing)
  in
  let _, missing =
    State.enumerators st enum |> List.fold ~init:(values, []) check
  in
  List.rev missing

let is_default { case; _ } =
  match case with Typed.Default -> true | Value _ -> false

(* What happens to a value that has no case. One of an enum must have one. *)
let otherwise st s (ty : Ty.t) cases : Typed.otherwise =
  let known = List.filter_map Fun.id cases in
  match (ty, Switch_stmt.header s |> Option.and_then span) with
  | Enum enum, Some at when not (List.exists is_default known) ->
      let is_whole = List.for_all Option.is_some cases in
      (match missing_enumerators st enum known with
      | _ :: _ as missing when is_whole ->
          report st (Errors.missing_cases at missing)
      | _ -> ());
      Impossible at
  | _ -> Nothing

(* The body of a clause without the `fallthrough;` that ends it. *)
let split_ending ~is_last body =
  match List.rev body with
  | Stmt_fallthrough _ :: rest when not is_last ->
      (List.rev rest, Typed.Falls_through)
  | _ -> (body, Typed.Leaves)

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
  | Stmt_fallthrough s ->
      report_at st s Errors.misplaced_fallthrough;
      [ invalid_stmt st ]
  (* [Resolve] has reported `defer`. *)
  | Stmt_defer _ | Stmt_error _ -> [ invalid_stmt st ]
  | Stmt_empty _ -> []

and stmt_opt st context s = Option.fold ~none:[] ~some:(stmt st context) s
and stmts st context list = List.concat_map (stmt st context) list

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

and switchable st h (header : Typed.header) : Typed.header =
  match header.condition.ty with
  | Integer _ | Bool | Enum _ | Error -> header
  | ( Floating _ | Void | Pointer _ | Optional _ | Nullptr | Function _
    | Struct _ | Abstract _ | Array _ | Slice _ ) as ty ->
      h
      |> Option.iter (fun h ->
          report_at st h (fun span -> Errors.not_switchable span ty));
      { header with condition = invalid }

and switch st context ~name s : Typed.stmt =
  let label = new_label st in
  let header, { Expression.holds; fails } =
    header_opt st (Switch_stmt.header s)
  in
  let header = switchable st (Switch_stmt.header s) header in
  let start = Flow.either holds fails in
  let leave = Flow.point st.flow in
  let clauses = Switch_stmt.clauses s in
  let cases =
    clauses
    |> List.map (fun clause ->
        Case_clause.labels clause
        |> List.map (written_case st ~ty:header.condition.ty))
  in
  let otherwise = otherwise st s header.condition.ty (List.concat cases) in
  let cases = List.map (List.filter_map Fun.id) cases in
  report_repeated st (List.concat cases);
  let context = inside label ~name Switch_ ~leave context in
  let last = List.length clauses - 1 in
  let clause i written clause : Typed.clause =
    let body, ending =
      split_ending ~is_last:(i = last) (Case_clause.body clause)
    in
    let cases = List.map (fun { case; _ } -> case) written in
    Flow.go_on st.flow (Flow.either (Flow.here st.flow) start);
    let body = stmts st context body in
    (match ending with
    | Leaves -> Flow.goto st.flow leave
    | Falls_through -> ());
    { cases; body; ending }
  in
  Flow.stop st.flow;
  let clauses =
    List.mapi (fun i (a, b) -> clause i a b) (List.combine cases clauses)
  in
  (match otherwise with
  | Nothing when not (List.exists is_default (List.concat cases)) ->
      Flow.go_on st.flow start
  | Nothing | Impossible _ -> ());
  Flow.arrive st.flow leave;
  Switch { label; header; clauses; otherwise }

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
