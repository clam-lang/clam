open Ast
open State

let param st p ty : Typed.param =
  { symbol = Statement.bind st (Param.name p) ty; ty }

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
  | Int | Bool | Pointer _ | Optional _ | Nullptr | Struct _ ->
      closing_brace body
      |> Option.iter (fun span ->
          report st (Errors.end_without_return span result));
      []

let body st symbol ~result block =
  let body = Statement.body st ~result block in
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

let constant st span value =
  match Constant.eval value with
  | Ok constant -> Some constant
  | Error error ->
      Errors.not_constant span error |> Option.iter (report st);
      None

(* As in C, a module's variable with no initializer is zero. *)
let variable st module_ v : Typed.variable option =
  match (top_level st module_ (Variable.name v), Variable.initializer_ v) with
  | Some (symbol, Variable ty), None ->
      span v
      |> Option.and_then (fun span ->
          constant st span (Expression.zero_at st span ty))
      |> Option.map (fun value -> { Typed.symbol; ty; value })
  | Some (symbol, Variable ty), Some e ->
      let value = Expression.expr st ~expected:ty e in
      Cst.Node.span (expr_syntax e)
      |> Option.and_then (fun span -> constant st span value)
      |> Option.map (fun value -> { Typed.symbol; ty; value })
  | Some (_, Function _), _ | None, _ -> None

let is_extern (token : Token.t) =
  match token.kind with Extern -> true | _ -> false

let variables st module_ decl =
  if List.exists is_extern (Var_decl.specifiers decl) then []
  else List.filter_map (variable st module_) (Var_decl.variables decl)

let run module_ ~resolved ~interface file =
  let st = create module_ ~resolved ~interface in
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
