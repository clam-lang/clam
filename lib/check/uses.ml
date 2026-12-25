open Ast

let rec without_parens e =
  match e with
  | Expr_paren p ->
      Option.fold ~none:e ~some:without_parens (Expr_paren.inner p)
  | _ -> e

let named resolved e =
  match without_parens e with
  | Expr_path p ->
      Expr_path.path p
      |> Option.and_then (fun path -> Resolve.use path resolved)
  | _ -> None

let collect resolved operand node =
  find_all operand node
  |> List.filter_map (named resolved)
  |> Symbol.Set.of_list

let addressed resolved =
  collect resolved (fun node ->
      match expr node with
      | Some (Expr_prefix p) when Expr_prefix.op p = Some Address_of ->
          Expr_prefix.operand p
      | _ -> None)

let assigned resolved =
  collect resolved (fun node ->
      match stmt node with
      | Some (Stmt_assign s) -> Assign_stmt.target s
      | _ -> None)
