open Ast
open State

let mark_assigned (st : State.t) = Option.iter (Flow.assign st.flow)

(* [None] for a variable with no name, which has been reported. *)
let typed_local v symbol slot initializer_ : Typed.local option =
  match (symbol, span v) with
  | Some symbol, Some span -> Some { symbol; slot; initializer_; span }
  | None, _ | _, None -> None

(* An `auto` declares one variable. *)
let report_inferred_several st = function
  | _ :: second :: _ -> report_at st (span second) Errors.inferred_several
  | [] | [ _ ] -> ()

let local st (v, ({ ty; _ } as slot : Ty.slot)) =
  let symbol = bind st (Variable.name v) slot in
  Option.iter (Flow.declare st.flow) symbol;
  let initializer_ =
    Variable.initializer_ v
    |> Option.map (Expression.expr st ~expected:(Ty.drop_outer_restrict ty))
  in
  if Option.is_some initializer_ then mark_assigned st symbol;
  typed_local v symbol slot initializer_

(* `auto x = e;`. Unlike other variables, [x] is not in scope in [e]. *)
let inferred_local (st : State.t) decl v =
  match Variable.initializer_ v with
  | None ->
      report_at st (span v) Errors.inferred_without_initializer;
      ignore (bind st (Variable.name v) (Ty.mutable_ Error));
      None
  | Some from ->
      let e =
        Expression.infer_non_void st ~within:(expr_span from) (Some from)
      in
      let slot = Interface.Elaborate.inferred st.elaborate decl ~from e.ty in
      typed_local v (bind st (Variable.name v) slot) slot (Some e)

(* What a declaration in a function leaves for the code after it. *)
type declared =
  | Local of Typed.local
  | Constant of Typed.expr
      (** `constexpr int N = 3;`, with the `3` as a literal. Each use of `N` is
          its value, so nothing is left to do when the program runs. *)
  | Reported of Source.Span.t
      (** a constant that has no value, or something with no name. What is wrong
          was reported. *)

(* What to do about a constant that has no value. *)
type missing_value =
  | Report
  | Already_reported
      (** a condition, as in `if (constexpr int N)`, or a declaration that is
          wrong already, as in `constexpr extern int N;` *)

let missing_value ~is_condition decl =
  match Modules.Storage_classes.of_variables decl with
  | Fit_together when not is_condition -> Report
  | Fit_together | Wrong _ | Syntax_error -> Already_reported

let constant st ~missing_value (type_ : Constant_expression.type_of_local) v =
  match (Variable.name v, Variable.initializer_ v) with
  | None, _ -> Reported (node_span v)
  | Some name, initializer_ -> (
      let value =
        Resolve.definition name st.resolved
        |> Option.and_then (fun symbol ->
            match initializer_ with
            | Some e -> Constant_expression.local st symbol ~name type_ e
            | None ->
                (match missing_value with
                | Report -> report_at st (span v) Modules.constant_without_value
                | Already_reported -> ());
                set_constant st symbol (Evaluated None);
                None)
      in
      match value with
      | Some value -> Constant (Expression.literal_of name.span value)
      | None -> Reported name.span)

let constants st ~is_condition decl =
  let variables = Var_decl.variables decl in
  let missing_value = missing_value ~is_condition decl in
  match Var_decl.ty decl with
  | Some written ->
      variable_types st written variables
      |> List.map (fun (v, slot) ->
          constant st ~missing_value (Declared slot) v)
  | None ->
      report_inferred_several st variables;
      List.map (constant st ~missing_value (Inferred_by decl)) variables

let variables st decl =
  let declared v = function
    | Some local -> Local local
    | None -> Reported (node_span v)
  in
  match (Var_decl.ty decl, Var_decl.variables decl) with
  | Some written, variables ->
      variable_types st written variables
      |> List.map (fun ((v, _) as typed) -> declared v (local st typed))
  | None, variables ->
      report_inferred_several st variables;
      List.map (fun v -> declared v (inferred_local st decl v)) variables

let local_type st decl =
  report_all st (Interface.Annotation.attributes (Type_def.attributes decl));
  match
    ( Option.bind (Type_def.name decl) (fun token ->
          Resolve.definition token st.resolved),
      Type_def.ty decl )
  with
  | Some symbol, Some written -> define_type st symbol written
  | _ -> ()

let declaration st ~is_condition = function
  | Decl_var decl ->
      report_all st (Interface.Annotation.attributes (Var_decl.attributes decl));
      report_all st (Interface.Annotation.alignas (Var_decl.alignas decl));
      if Var_decl.is_constexpr decl then constants st ~is_condition decl
      else variables st decl
  | Decl_type decl ->
      local_type st decl;
      []
  | Decl_error decl -> [ Reported (node_span decl) ]
  | Decl_fn _ | Decl_static_assert _ | Decl_macro _ | Decl_attr _
  | Decl_module _ | Decl_module_type _ | Decl_using _ ->
      []

(* Statements that are written as the node. One with no tokens has been
   reported. *)
let of_node node kinds : Typed.stmt list =
  match span node with
  | Some span -> List.map (fun kind : Typed.stmt -> { kind; span }) kinds
  | None -> []

let locals =
  List.filter_map (function
    | Local local -> Some local
    | Constant _ | Reported _ -> None)

(* What stands for the constants in a header with no value, before the statement
   that the header is of. So a `constexpr` function with one never runs. *)
let reported_in declared : Typed.stmt_kind list =
  declared
  |> List.filter_map (function
    | Reported _ -> Some Typed.Invalid_stmt
    | Local _ | Constant _ -> None)

let statements declared : Typed.stmt list =
  declared
  |> List.filter_map (function
    | Local l -> Some { Typed.kind = Local l; span = l.span }
    | Reported span -> Some { kind = Invalid_stmt; span }
    | Constant _ -> None)

let load_variable ({ symbol; slot; span; _ } : Typed.local) =
  typed span
    (Load { place = Variable symbol; slot })
    (Ty.drop_outer_restrict slot.ty)

let variable_condition st h
    ({ symbol; slot; initializer_; _ } as variable : Typed.local) =
  let ty = Ty.drop_outer_restrict slot.ty in
  let condition =
    match (ty, initializer_) with
    | ( ( Function _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _
        | Slice _ ),
        _ ) ->
        report_at st (span h) (fun span -> Errors.not_a_condition span ty);
        invalid (node_span h)
    | _, None ->
        report_at st (span h) (fun span ->
            Errors.unset span (Symbol.name symbol) ty);
        invalid (node_span h)
    | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _
        | Nullptr | Enum _ | Error ),
        Some _ ) ->
        load_variable variable
  in
  (condition, Expression.simple_outcomes st condition)

type header = {
  typed : Typed.header;
  outcomes : Expression.outcomes;
  reported : Typed.stmt_kind list;
}

(* With no condition written, the declared variable is the condition. *)
let declared_in_header st h =
  let is_condition = Option.is_none (Cond_header.condition h) in
  Cond_header.declaration h
  |> Option.fold ~none:[] ~some:(declaration st ~is_condition)

let header st h =
  let declared = declared_in_header st h in
  let condition, outcomes =
    match (Cond_header.condition h, List.rev declared) with
    | None, Local last :: _ -> variable_condition st h last
    | None, Constant value :: _ -> (value, Expression.simple_outcomes st value)
    | None, Reported span :: _ ->
        let condition = invalid span in
        (condition, Expression.simple_outcomes st condition)
    | e, _ -> Expression.condition st ~within:(node_span h) e
  in
  {
    typed = { declared = locals declared; condition };
    outcomes;
    reported = reported_in declared;
  }

let header_opt st h ~within =
  match h with
  | Some h -> header st h
  | None ->
      let condition, outcomes = Expression.condition st ~within None in
      { typed = { declared = []; condition }; outcomes; reported = [] }

let compound_assignment st op ~at ~target (lhs : Expression.side) rhs :
    Typed.stmt_kind list =
  Expression.operation st op lhs rhs ~at
  |> Option.fold ~none:[]
       ~some:(fun ({ rhs; computed_in; _ } : Expression.operation) ->
         let target_ty = lhs.value.ty in
         let compound = Some { Typed.op; at; target_ty; computed_in } in
         [ Typed.Assign { target; compound; value = rhs } ])

let assign st written (target : Typed.accessed) ty op ~at ~within value :
    Typed.stmt_kind list =
  match (op : assign_op) with
  | Assign ->
      let at = Option.fold ~none:at ~some:expr_span value in
      let value =
        Expression.assigned st ~within target.place ~expected:ty ~at value
      in
      [ Assign { target; compound = None; value } ]
  | Op_assign op ->
      let found = Expression.infer_opt st ~within value in
      value
      |> Option.fold ~none:[] ~some:(fun value ->
          compound_assignment st op ~at ~target
            { written; value = typed (expr_span written) (Load target) ty }
            { written = value; value = found })

(* [op=] reads its target first, and [=] does not. *)
let assign_target st op target =
  match (op : assign_op) with
  | Assign -> Expression.target st target
  | Op_assign _ -> Expression.target_to_update st target

let assignment st s =
  let value = Assign_stmt.value s and within = node_span s in
  match (Assign_stmt.target s, Assign_stmt.op s) with
  | Some target, Some op ->
      let assignment =
        match assign_target st op target with
        | Some (access, ty) ->
            assign st target access ty op ~at:(operator_span s) ~within value
        | None ->
            ignore (Expression.expr_opt st ~within ~expected:Error value);
            []
      in
      mark_assigned st (Uses.named st.resolved target);
      of_node s assignment
  | _ ->
      ignore (Expression.expr_opt st ~within ~expected:Error value);
      []

let returned st s ~(result : Ty.t) : Typed.expr option =
  match (Return_stmt.value s, result) with
  | None, (Void | Error) -> None
  | ( None,
      ( Integer _ | Floating _ | Bool | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
      | Array _ | Slice _ ) ) ->
      report_at st (span s) (fun span ->
          Errors.return_without_value span result);
      None
  | Some e, Void ->
      report_expr st e Errors.return_with_value;
      None
  | ( Some e,
      ( Integer _ | Floating _ | Bool | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
      | Array _ | Slice _ | Error ) ) ->
      Some (Expression.expr st ~expected:result e)

(* Those of a declaration are its own, which [declaration] reports, and [defer]
   reports those of a `defer`. *)
let attributes_before = function
  | Stmt_decl _ | Stmt_defer _ -> []
  | s -> stmt_attributes s

(* What a `break` or a `continue` can name, and what is deferred when it does.

   Both are lists in the [context] of a statement, with the innermost first. This
   is a program with a jump out of two of them:

     void done(int x) {}

     int f(int n) {
         outer: loop {
             defer done(1);
             switch (n) {
                 case 0:
                     defer done(2);
                     break outer;
                 default:
                     break;
             }
             n -= 1;
         }
         return n;
     }

   At the `break outer;` the context is

     enclosing    switch                 outer
                  outside: [ done(1) ]   outside: [ ]
     deferred     [ done(2); done(1) ]

   where "outside" is [deferred_outside], what was deferred already when the loop
   or the `switch` was entered. Leaving it does not run those. So

     break;          leaves the switch, and runs done(2)
     break outer;    leaves the loop, and runs done(2), then done(1) *)

type kind = Loop of { next : Flow.point } | Switch_

type enclosing = {
  label : Typed.label;
  name : string option;
  kind : kind;
  leave : Flow.point;
  deferred_outside : Deferred.t list;  (** that leaving it does not run *)
}

type within =
  | Function_body
  | Deferred_statement of { outside : enclosing list }

type next = Next_case | Another_statement

type context = {
  result : Ty.t;
  within : within;
  enclosing : enclosing list;
  deferred : Deferred.t list;
  next : next;
}
(** The function's result, the loops and `switch`es around a statement and what
    is deferred in the blocks around it, the innermost first, and whether a case
    comes right after the statement. In a deferred statement these are only
    those inside it. *)

let inside label ~name kind ~leave context =
  {
    context with
    enclosing =
      { label; name; kind; leave; deferred_outside = context.deferred }
      :: context.enclosing;
    next = Another_statement;
  }

(* The context of a deferred statement. It runs at the exits of its block, so
   there is nothing in it that a jump could leave but the loops inside it. Those
   around it are kept only to say why a jump is wrong:

     loop {
         defer { break; }        cannot leave a deferred statement
         break;
     } *)
let inside_deferred context =
  let outside =
    match context.within with
    | Function_body -> context.enclosing
    | Deferred_statement { outside } -> context.enclosing @ outside
  in
  {
    context with
    within = Deferred_statement { outside };
    enclosing = [];
    deferred = [];
    next = Another_statement;
  }

(* What control can only get to by leaving a deferred statement. *)
let out_of_reach context =
  match context.within with
  | Function_body -> []
  | Deferred_statement { outside } -> outside

let is_named name enclosing =
  Option.equal String.equal enclosing.name (Some name)

(* What was reported is taken to go elsewhere, so that nothing after it is
   reported because of it. *)
let invalid_stmt (st : State.t) node =
  Flow.stop st.flow;
  of_node node [ Typed.Invalid_stmt ]

let rejected_jump st s diagnostic =
  report_at st (span s) diagnostic;
  invalid_stmt st s

(* What is deferred inside the loop or `switch` that a jump leaves or continues
   runs before the jump. [deferred_outside] is the end of the list
   [context.deferred], so what is before that end is what is inside. *)
let jump_to (st : State.t) context s { deferred_outside; _ } point jump :
    Typed.stmt list =
  let rec inside deferred =
    match deferred with
    | first :: rest when List.compare_lengths deferred deferred_outside > 0 ->
        first :: inside rest
    | _ -> []
  in
  let deferred = Deferred.run st ~at:(span s) (inside context.deferred) in
  Flow.goto st.flow point;
  deferred @ of_node s [ jump ]

let break_to st context s enclosing =
  jump_to st context s enclosing enclosing.leave (Break enclosing.label)

let no_label st context s (token : Token.t) name ~leaves =
  if List.exists (is_named name) (out_of_reach context) then
    rejected_jump st s leaves
  else (
    report st (Errors.no_such_label token.span name);
    invalid_stmt st s)

let break st context s =
  let leaves = Errors.leaves_deferred "break" in
  match (Break_stmt.label s, context.enclosing) with
  | None, innermost :: _ -> break_to st context s innermost
  | None, [] ->
      rejected_jump st s
        (if List.is_empty (out_of_reach context) then Errors.nothing_to_leave
         else leaves)
  | Some token, enclosing -> (
      match Token.name token with
      | None -> invalid_stmt st s
      | Some name -> (
          match List.find_opt (is_named name) enclosing with
          | Some enclosing -> break_to st context s enclosing
          | None -> no_label st context s token name ~leaves))

let continue_to st context s enclosing next =
  jump_to st context s enclosing next (Continue enclosing.label)

(* The innermost loop. *)
let loop_of enclosing =
  enclosing
  |> List.find_map (fun ({ kind; _ } as enclosing) ->
      match kind with
      | Loop { next } -> Some (enclosing, next)
      | Switch_ -> None)

let continue st context s =
  let leaves = Errors.leaves_deferred "continue" in
  match Continue_stmt.label s with
  | None -> (
      match (loop_of context.enclosing, loop_of (out_of_reach context)) with
      | Some (enclosing, next), _ -> continue_to st context s enclosing next
      | None, Some _ -> rejected_jump st s leaves
      | None, None -> rejected_jump st s Errors.nothing_to_continue)
  | Some token -> (
      match Token.name token with
      | None -> invalid_stmt st s
      | Some name -> (
          match List.find_opt (is_named name) context.enclosing with
          | Some ({ kind = Loop { next }; _ } as enclosing) ->
              continue_to st context s enclosing next
          | Some { kind = Switch_; _ } ->
              report st (Errors.continue_of_switch token.span name);
              invalid_stmt st s
          | None -> no_label st context s token name ~leaves))

let return (st : State.t) context s : Typed.stmt list =
  match context.within with
  | Deferred_statement _ -> rejected_jump st s (Errors.leaves_deferred "return")
  | Function_body ->
      let value = returned st s ~result:context.result in
      let deferred = Deferred.run st ~at:(span s) context.deferred in
      Flow.stop st.flow;
      of_node s [ Typed.Return { value; deferred } ]

(* What a `switch` is on *)

(* As in [header], with no expression the declared variable is the operand. *)
let selection st h =
  let declared = declared_in_header st h in
  let operand : Cases.operand =
    match (Cond_header.condition h, List.rev declared) with
    | None, Constant value :: _ -> { value; place = None }
    | None, Reported span :: _ -> { value = invalid span; place = None }
    | None, Local ({ slot; initializer_ = Some _; _ } as variable) :: _ ->
        { value = load_variable variable; place = Some slot }
    | None, Local { symbol; slot; initializer_ = None; _ } :: _ ->
        report_at st (span h) (fun span ->
            Errors.unset span (Symbol.name symbol) slot.ty);
        { value = invalid (node_span h); place = None }
    | e, _ ->
        let value, place = Expression.selection st ~within:(node_span h) e in
        { value; place }
  in
  (declared, operand)

let switchable st h ({ value; _ } as operand : Cases.operand) : Cases.operand =
  match value.ty with
  | Integer _ | Bool ->
      { operand with value = Expression.promote value ~at:(node_span h) }
  | Enum _ | Enum_union _ | Error -> operand
  | ( Floating _ | Void | Pointer _ | Optional _ | Nullptr | Function _
    | Struct _ | Union _ | Abstract _ | Array _ | Slice _ ) as ty ->
      report_at st (span h) (fun span -> Errors.not_switchable span ty);
      { operand with value = invalid (node_span h) }

(* The end of a clause leads to the next one, so `[[fallthrough]];` only says
   that it is meant. *)
let attribute_declaration st context decl : Typed.stmt list =
  let meaning, diagnostics = Interface.Annotation.declaration decl in
  report_all st diagnostics;
  match (meaning, context.next) with
  | Nothing, _ -> []
  | Fallthrough _, Next_case ->
      Flow.mark_fallthrough st.flow;
      []
  | Fallthrough span, Another_statement ->
      report st (Interface.Annotation.misplaced_fallthrough span);
      invalid_stmt st decl

(* Control comes to a clause from the end of the one before it. *)
let fall_into (st : State.t) cases written =
  let report_here =
    report_at st (Case_clause.labels written |> List.find_map span)
  in
  (match Flow.falls_through st.flow with
  | Some (Marked | Unmarked) when List.exists Cases.binds cases ->
      report_here Errors.falls_into_binding
  | Some Unmarked -> report_here Errors.falls_through
  | Some Marked | None -> ());
  Flow.enter_case st.flow

(* As in C, the body of an `if` or a loop is a block without braces too, so a
   `defer` that is all of it runs at once. *)
let warn_of_lone_defer st body s =
  match s with
  | Stmt_defer s -> report_at st (span s) (Errors.defer_alone body)
  | _ -> ()

let then_body s : Errors.body =
  match If_stmt.else_ s with None -> If_without_else | Some _ -> Other_body

(* Statements *)

let for_item st : for_item -> Typed.stmt list = function
  | Item_expr e ->
      [ { kind = Expr (Expression.infer st e); span = expr_span e } ]
  | Item_assign s -> assignment st s

let rec stmt st context s : Typed.stmt list = named_stmt st context ~name:None s

(* [name] is the label written before it, which only a loop or a `switch` can
   have. *)
and named_stmt st context ~name s : Typed.stmt list =
  report_all st (Interface.Annotation.attributes (attributes_before s));
  match s with
  | Stmt_decl (Decl_attr decl) -> attribute_declaration st context decl
  | Stmt_decl decl -> statements (declaration st ~is_condition:false decl)
  | Stmt_block b -> of_node b [ Typed.Block (block st context b) ]
  | Stmt_return s -> return st context s
  | Stmt_expr s ->
      let e = Expr_stmt.expr s in
      of_node s [ Typed.Expr (Expression.infer_opt st ~within:(node_span s) e) ]
  | Stmt_assign s -> assignment st s
  | Stmt_if s -> of_node s (if_ st context s)
  | Stmt_while s -> of_node s (while_ st context ~name s)
  | Stmt_do s -> of_node s [ do_ st context ~name s ]
  | Stmt_for s -> of_node s [ for_ st context ~name s ]
  | Stmt_loop s -> of_node s [ loop st context ~name s ]
  | Stmt_switch s -> of_node s (switch st context ~name s)
  | Stmt_break s -> break st context s
  | Stmt_continue s -> continue st context s
  | Stmt_labeled s ->
      let name = Option.bind (Labeled_stmt.label s) Token.name in
      Labeled_stmt.body s
      |> Option.fold ~none:[] ~some:(named_stmt st context ~name)
  | Stmt_defer s -> defer st context ~ends:None s []
  | Stmt_error s -> invalid_stmt st s
  | Stmt_empty _ -> []

(* The statement that is the body of another is a block of its own. *)
and body_of st context ~of_ s =
  Option.iter (warn_of_lone_defer st of_) s;
  stmts st context ~ends:None (Option.to_list s)

and block st context b =
  stmts st context ~ends:(closing_brace b) (Block.stmts b)

(* All of a block. [ends] is what shows its end. A `defer` takes the rest of the
   block with it, as it changes what each exit there does:

     a; defer d; b; c;        stmt a, then defer d ~rest:[ b; c ] *)
and stmts st context ~ends = function
  | [] -> []
  | Stmt_defer s :: rest -> defer st context ~ends s rest
  | [ last ] -> stmt st context last
  | s :: rest ->
      let first = stmt st { context with next = Another_statement } s in
      first @ stmts st context ~ends rest

(* [rest] is what comes after the `defer` in its block. It is checked with the
   deferred statement in the context, where each exit finds it. The end of the
   block is an exit too. *)
and defer st context ~ends s rest =
  report_all st
    (Interface.Annotation.attributes (stmt_attributes (Stmt_defer s)));
  let check () : Typed.stmt list =
    let body = Option.to_list (Defer_stmt.body s) in
    let body = stmts st (inside_deferred context) ~ends:None body in
    of_node s [ Typed.Block body ]
  in
  let deferred = Deferred.create st check in
  let context = { context with deferred = deferred :: context.deferred } in
  let rest = stmts st context ~ends rest in
  let at_end = Deferred.run st ~at:ends [ deferred ] in
  Deferred.report st deferred;
  rest @ at_end

and if_ st context s : Typed.stmt_kind list =
  let { typed = header; outcomes = { holds; fails }; reported } =
    header_opt st (If_stmt.header s) ~within:(node_span s)
  in
  let then_, else_ =
    Flow.branch st.flow
      (holds, fun () -> body_of st context ~of_:(then_body s) (If_stmt.then_ s))
      (fails, fun () -> body_of st context ~of_:Other_body (If_stmt.else_ s))
  in
  reported @ [ If { header; then_; else_ } ]

and while_ st context ~name s : Typed.stmt_kind list =
  in_loop st context ~name s @@ fun label ~next:_ ~leave context ->
  let { typed = header; outcomes; reported } =
    header_opt st (While_stmt.header s) ~within:(node_span s)
  in
  loop_while st leave header.condition outcomes;
  let body = body_of st context ~of_:Other_body (While_stmt.body s) in
  Flow.stop st.flow;
  reported @ [ Typed.While { label; header; body } ]

and do_ st context ~name s : Typed.stmt_kind =
  in_loop st context ~name s @@ fun label ~next ~leave context ->
  let body = body_of st context ~of_:Other_body (Do_stmt.body s) in
  Flow.arrive st.flow next;
  let { typed = { condition; _ }; outcomes; reported = _ } =
    header_opt st (Do_stmt.header s) ~within:(node_span s)
  in
  loop_while st leave condition outcomes;
  Flow.stop st.flow;
  Typed.Do { label; body; condition }

and for_ st context ~name s : Typed.stmt_kind =
  let init : Typed.stmt list =
    match For_stmt.init s with
    | Some (For_declaration decl) ->
        statements (declaration st ~is_condition:false decl)
    | Some (For_items items) -> List.concat_map (for_item st) items
    | Some For_nothing | None -> []
  in
  in_loop st context ~name s @@ fun label ~next ~leave context ->
  let condition =
    For_stmt.condition s
    |> Option.map (fun e ->
        let condition, outcomes =
          Expression.condition st ~within:(expr_span e) (Some e)
        in
        loop_while st leave condition outcomes;
        condition)
  in
  let body = body_of st context ~of_:Other_body (For_stmt.body s) in
  Flow.arrive st.flow next;
  let step = List.concat_map (for_item st) (For_stmt.step s) in
  Flow.stop st.flow;
  Typed.For { label; init; condition; step; body }

and loop st context ~name s : Typed.stmt_kind =
  in_loop st context ~name s @@ fun label ~next:_ ~leave:_ context ->
  let body =
    Loop_stmt.body s |> Option.fold ~none:[] ~some:(block st context)
  in
  Flow.stop st.flow;
  Typed.Loop { label; body }

(* What a loop does on each iteration. What it assigns to may have been assigned
   to when an iteration starts, so what is known of that is forgotten. [check]
   ends where control goes back to the start.

   The four loops differ in where the condition is, and where `continue` goes:

     while           do              for             loop
     ------------    ------------    ------------    ------------
     condition       body            condition       body
     body            next:           body
                     condition       next:
                                     step

   [next] is the point that a `continue` goes to. Where it has no line, that is
   the start of the loop, and nothing more is learned there. Every `break` and every
   condition that fails goes to [leave]. {!Flow} has a drawing of a `while`. *)
and in_loop :
    'k 'result.
    State.t ->
    context ->
    name:string option ->
    'k node ->
    (Typed.label -> next:Flow.point -> leave:Flow.point -> context -> 'result) ->
    'result =
 fun st context ~name s check ->
  let label = new_label st in
  let next = Flow.point st.flow and leave = Flow.point st.flow in
  Flow.forget st.flow (Uses.assigned st.resolved (syntax s));
  let loop =
    check label ~next ~leave (inside label ~name (Loop { next }) ~leave context)
  in
  Flow.arrive st.flow leave;
  loop

(* The loop is left where the condition fails, and goes on where it holds. One on
   `true` is not left here, so this needs no `return` after the loop:

     int wait() { while (true) {} } *)
and loop_while (st : State.t) leave condition
    ({ holds; fails } : Expression.outcomes) =
  if not (Constant.is_true condition) then (
    Flow.go_on st.flow fails;
    Flow.goto st.flow leave);
  Flow.go_on st.flow holds

(* Control comes to a clause from the operand, with what is known at [start], or
   from the end of the clause before it:

              switch (n)                   start
            /     |      \
        case 0  case 1  no label is for it
          |       |        |
        body ---> body     |               falls through
                  |        |
                break      |               goto leave
                   \       |
                    +------+               arrive leave

   The line on the right is there only for a `switch` with no `default` that need
   not cover every value: one on an integer, and not one on an enum. *)
and switch st context ~name s : Typed.stmt_kind list =
  let label = new_label st in
  let clauses = Switch_stmt.clauses s in
  let declared, operand, otherwise_at =
    match Switch_stmt.header s with
    | None ->
        let value = invalid (node_span s) in
        let none : Cases.operand = { value; place = None } in
        ([], none, None)
    | Some h ->
        let declared, operand = selection st h in
        let operand = switchable st h operand in
        (declared, operand, span h)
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
    in_clauses st context operand ~start (List.combine cases clauses)
  in
  Flow.goto st.flow leave;
  (match otherwise with
  | Nothing when not (List.exists Cases.is_default (List.concat cases)) ->
      Flow.go_on st.flow start
  | Nothing | Impossible _ -> ());
  Flow.arrive st.flow leave;
  let header : Typed.header =
    { declared = locals declared; condition = operand.value }
  in
  reported_in declared @ [ Switch { label; header; clauses; otherwise } ]

and in_clauses st context operand ~start = function
  | [] -> []
  | (cases, written) :: rest ->
      let next = if List.is_empty rest then Another_statement else Next_case in
      fall_into st cases written;
      let clause =
        clause st { context with next } operand ~start cases written
      in
      clause :: in_clauses st context operand ~start rest

and clause st context operand ~start cases written : Typed.clause =
  Flow.go_on st.flow (Flow.either (Flow.here st.flow) start);
  let bound =
    Cases.bound st operand cases
    |> List.filter_map (fun ({ token; ty; case; by } : Cases.bound) ->
        bind st (Some token) (Ty.mutable_ ty)
        |> Option.map (fun symbol -> { Typed.symbol; case; ty; by }))
  in
  let body = stmts st context ~ends:None (Case_clause.body written) in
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

let body st ~result written =
  report_repeated_labels st written;
  block st
    {
      result;
      within = Function_body;
      enclosing = [];
      deferred = [];
      next = Another_statement;
    }
    written
