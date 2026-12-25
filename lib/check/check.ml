open Ast
open State

let param (st : State.t) p ty : Typed.param =
  let constness =
    match Param.ty p with
    | Some written when not (Ty.is_error ty) ->
        Interface.Elaborate.param_constness st.elaborate written
    | Some _ | None -> Mutable
  in
  let slot = Ty.qualify constness (Ty.mutable_ ty) in
  { symbol = Statement.bind st (Param.name p) slot; ty }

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

let closing_brace body =
  match List.rev (Cst.Node.tokens (syntax body)) with
  | { token = { kind = RBrace; span; _ }; _ } :: _ -> Some span
  | _ -> None

(* What follows the end of a function's body, when it can be reached. *)
let ending st name ~(result : Ty.t) body : Typed.stmt list =
  match result with
  | Void | Error -> []
  | Integer ty when Integer.equal ty Integer.int && String.equal name "main" ->
      [ Return (Some (typed (Int Z.zero) result)) ]
  | Integer _ | Floating _ | Bool | Pointer _ | Optional _ | Nullptr
  | Function _ | Struct _ | Abstract _ | Array _ | Slice _ ->
      closing_brace body
      |> Option.iter (fun span ->
          report st (Errors.end_without_return span result));
      []

let body (st : State.t) symbol ~result block =
  Flow.start st.flow;
  let body = Statement.body st ~result block in
  if Flow.is_reachable st.flow then
    body @ ending st (Symbol.name symbol) ~result block
  else body

(* What a body takes and returns must have a size. *)
let sized st node ty =
  match (Ty.abstract ty, Option.bind node span) with
  | Some symbol, Some span ->
      report st (Interface.Elaborate.incomplete symbol span);
      Ty.Error
  | Some _, None -> Error
  | None, _ -> ty

let function_ st module_ decl : Typed.fn option =
  match (Fn_decl.body decl, top_level st module_ (Fn_decl.name decl)) with
  | Some block, Some (symbol, Function { params; result; _ })
    when List.compare_lengths params (Fn_decl.params decl) = 0 ->
      let sized_param p ty = sized st (Param.ty p) ty |> param st p in
      let params = List.map2 sized_param (Fn_decl.params decl) params in
      let result = sized st (Fn_decl.result decl) result in
      Some { symbol; params; result; body = body st symbol ~result block }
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
      span v |> Option.iter (fun span -> report st (Errors.no_initializer span));
      None
  | Some (symbol, Variable { ty; _ }), Some e ->
      let value = Expression.expr st ~expected:ty e in
      Cst.Node.span (expr_syntax e)
      |> Option.and_then (fun span -> constant st span value)
      |> Option.map (fun value -> { Typed.symbol; ty; value })
  | Some (_, (Function _ | Constant _)), _ | None, _ -> None

let is_extern (token : Token.t) =
  match token.kind with Extern -> true | _ -> false

let variables st module_ decl =
  if List.exists is_extern (Var_decl.specifiers decl) then []
  else List.filter_map (variable st module_) (Var_decl.variables decl)

(* Names of constants are to come, with `constexpr`. *)
let names_in e =
  find_all
    (fun node ->
      match Cst.Node.kind node with Cst.Path -> Cst.Node.span node | _ -> None)
    (expr_syntax e)

let name_in_length span =
  Diagnostic.not_implemented span "a name in the length of an array is"

let constant_length st e =
  let value = Expression.infer st (Some e) in
  let rejected diagnostic =
    ignore (reject st e diagnostic);
    None
  in
  match (value.ty, Constant.eval value, Cst.Node.span (expr_syntax e)) with
  | Integer _, Ok constant, _ -> Some (Constant.int_of constant)
  | Integer _, Error error, Some span ->
      Errors.length_not_constant span error |> Option.iter (report st);
      None
  | (Integer _ | Error), _, _ -> None
  | ty, _, _ -> rejected (fun span -> Errors.length_not_integer span ty)

let rec length target e =
  match names_in e with
  | _ :: _ as names -> Error (List.map name_in_length names)
  | [] -> (
      let st =
        create target
          (Symbol.Module_id.of_path "<length>")
          ~resolved:Resolve.empty ~interface:Interface.empty
          ~length:(length target) ~addressed:Symbol.Set.empty
      in
      match (constant_length st e, diagnostics st) with
      | Some length, [] -> Ok length
      | _, diagnostics -> Error diagnostics)

let run target module_ ~resolved ~interface file =
  let st =
    create target (Modules.id module_) ~resolved ~interface
      ~length:(length target)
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
  ({ Typed.functions; variables; structs = structs st }, diagnostics st)
