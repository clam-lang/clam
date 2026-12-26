open Ast
open State

(* [Resolve] does not look up the types in a function's header. *)
let qualifiers_named (st : State.t) module_ path =
  match Modules.lookup path module_ with
  | Ok (Some { symbol; _ }) ->
      Symbols.find_opt symbol st.interface.types
      |> Option.fold ~none:Ty.unqualified ~some:(fun (slot : Ty.slot) ->
          slot.qualifiers)
  | Ok None | Error _ -> Ty.unqualified

let param (st : State.t) module_ p ty : Typed.param =
  let qualifiers =
    match Param.ty p with
    | Some written when not (Ty.is_error ty) ->
        Interface.Elaborate.param_qualifiers written
          ~named:(qualifiers_named st module_)
    | Some _ | None -> Ty.unqualified
  in
  let slot = Ty.qualify qualifiers (Ty.mutable_ ty) in
  { symbol = bind st (Param.name p) slot; ty }

(* The symbol and type [Interface] gave a function at the module's top level.
   [None] when its declaration has been reported. *)
let top_level (st : State.t) module_ (token : Token.t option) =
  match Option.bind token Token.name with
  | None -> None
  | Some name -> (
      match Modules.find name module_ with
      | Some (Known { symbol; _ }) ->
          Symbols.find_opt symbol st.interface.values
          |> Option.map (fun (value : Interface.value) -> (symbol, value.kind))
      | Some (Unknown | Not_implemented _) | None -> None)

(* For a body whose end can be reached. *)
let check_end st ~(result : Ty.t) body =
  match result with
  | Void | Error -> ()
  | Integer _ | Floating _ | Bool | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
  | Array _ | Slice _ ->
      report_at st (closing_brace body) (fun span ->
          Errors.end_without_return span result)

let body (st : State.t) ~result block =
  Flow.start st.flow;
  let body = Statement.body st ~result block in
  if Flow.is_reachable st.flow then check_end st ~result block;
  body

(* What a body takes and returns must have a size. *)
let sized st node ty =
  match State.incomplete st ty with
  | Some diagnostic ->
      report_at st (Option.bind node span) diagnostic;
      Ty.Error
  | None -> ty

let function_ st module_ decl : Typed.fn option =
  match (Fn_decl.body decl, top_level st module_ (Fn_decl.name decl)) with
  | Some block, Some (symbol, Function { params; result; _ })
    when List.compare_lengths params (Fn_decl.params decl) = 0 ->
      let sized_param p ty = sized st (Param.ty p) ty |> param st module_ p in
      let params = List.map2 sized_param (Fn_decl.params decl) params in
      let result = sized st (Fn_decl.result decl) result in
      Some { symbol; params; result; body = body st ~result block }
  | _ -> None

let constant st span value =
  match Constant.eval value with
  | Ok constant -> Some constant
  | Error error ->
      Errors.not_constant span error |> Option.iter (report st);
      None

let variable st module_ v : Typed.variable option =
  match (top_level st module_ (Variable.name v), Variable.initializer_ v) with
  | Some (_, Variable _), None ->
      report_at st (span v) Errors.no_initializer;
      None
  | Some (symbol, Variable { ty; _ }), Some e ->
      let value = Expression.expr st ~expected:ty e in
      Cst.Node.span (expr_syntax e)
      |> Option.and_then (fun span -> constant st span value)
      |> Option.map (fun value -> { Typed.symbol; ty; value })
  | Some (_, (Function _ | Constant _ | Expression _)), _ | None, _ -> None

let is_extern (token : Token.t) =
  match token.kind with Extern -> true | _ -> false

let variables st module_ decl =
  if List.exists is_extern (Var_decl.specifiers decl) then []
  else List.filter_map (variable st module_) (Var_decl.variables decl)

(* Other constants can be named when there is `constexpr`. *)
let names_other_than names e =
  let is_known path =
    match Path.segments path with
    | [ token ] ->
        Token.name token
        |> Option.exists (fun name -> String.Map.mem name names)
    | _ -> false
  in
  find_all
    (fun node ->
      match Ast.expr node with
      | Some (Expr_path e) -> (
          match Expr_path.path e with
          | Some path when is_known path -> None
          | Some path -> span path
          | None -> None)
      | _ -> (
          match Cst.Node.kind node with
          | Cst.TyName -> Cst.Node.span node
          | _ -> None))
    (expr_syntax e)

let name_in_constant (use : Interface.Elaborate.use) span =
  Diagnostic.not_implemented span
    (match use with
    | Length -> "a name in the length of an array is"
    | Enumerator ->
        "a name in the value of an enumerator, other than one before it, is"
    | Width -> "a name in the width of a bit-field is"
    | Assertion _ -> "a name in the condition of a `static_assert` is")

let not_a_constant (use : Interface.Elaborate.use) =
  match use with
  | Length -> Errors.length_not_constant
  | Enumerator -> Errors.enumerator_not_constant
  | Width -> Errors.width_not_constant
  | Assertion _ -> Errors.assertion_not_constant

let integer_constant st use e : Interface.Elaborate.constant_value option =
  let value = Expression.infer st (Some e) in
  match (value.ty, Constant.eval value, Cst.Node.span (expr_syntax e)) with
  | Integer ty, Ok constant, _ -> Some { ty; value = Constant.int_of constant }
  | Bool, Ok constant, _ ->
      Some { ty = Integer.int; value = Constant.int_of constant }
  | (Integer _ | Bool), Error error, Some span ->
      not_a_constant use span error |> Option.iter (report st);
      None
  | (Integer _ | Bool | Error), _, _ -> None
  | ty, _, _ ->
      report_expr st e (fun span -> Errors.not_an_integer span ty);
      None

let check_use st (use : Interface.Elaborate.use) e
    (found : Interface.Elaborate.constant_value option) =
  match use with
  | Length | Enumerator | Width -> ()
  | Assertion { message } -> (
      let message = Option.bind message (Expression.message st) in
      match found with
      | Some { value; _ } when Z.sign value = 0 ->
          report_expr st e (fun span -> Errors.assertion_failed span message)
      | Some _ | None -> ())

(* What the names in a constant expression stand for. *)
let constants module_ names =
  let add interface
      (index, (name, ({ ty; value } : Interface.Elaborate.constant_value))) =
    let symbol = Symbol.make module_ ~index name in
    let kind = Interface.Constant (Integer_constant { ty; value }) in
    let values =
      Symbols.add symbol
        { Interface.kind; linkage = Native }
        interface.Interface.values
    in
    { interface with values }
  in
  String.Map.bindings names
  |> List.mapi (fun index named -> (index, named))
  |> List.fold ~init:Interface.empty add

(* A long enum would take quadratic time if every value had a scope with all the
   names before it. *)
let only_written_in e names =
  let path node =
    match Ast.expr node with
    | Some (Expr_path e) -> Expr_path.path e
    | _ -> None
  in
  let written =
    find_all path (expr_syntax e)
    |> List.concat_map Path.segments
    |> List.filter_map Token.name
  in
  written
  |> List.filter_map (fun name ->
      String.Map.find_opt name names |> Option.map (fun known -> (name, known)))
  |> String.Map.of_list

let rec constant target use ~names e : Interface.Elaborate.evaluated =
  let names = only_written_in e names in
  match names_other_than names e with
  | _ :: _ as unknown ->
      { found = None; diagnostics = List.map (name_in_constant use) unknown }
  | [] ->
      let module_ = Symbol.Module_id.built_in "<constant>" in
      let interface = constants module_ names in
      let symbols =
        List.map (fun (symbol, _) -> symbol) (Symbols.bindings interface.values)
      in
      let resolved, diagnostics = Resolve.in_expression symbols e in
      let st =
        create target module_ ~resolved ~interface ~constant:(constant target)
          ~addressed:Symbol.Set.empty
      in
      let found = integer_constant st use e in
      check_use st use e found;
      { found; diagnostics = diagnostics @ State.diagnostics st }

let run target module_ ~resolved ~interface file =
  let st =
    create target (Modules.id module_) ~resolved ~interface
      ~constant:(constant target)
      ~addressed:(Uses.addressed resolved (syntax file))
  in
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
  functions
  |> List.concat_map Failures.in_function
  |> List.iter (fun ({ at; undefined } : Failures.t) ->
      report st (Errors.always_fails at undefined));
  let typed : Typed.t =
    {
      module_ = Modules.id module_;
      next_index = Resolve.next_index resolved;
      functions;
      variables;
      structs = structs st;
    }
  in
  (typed, diagnostics st)
