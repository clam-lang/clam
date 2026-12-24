type t = Reachable | Unreachable

let always_true condition =
  match Constant.eval condition with
  | Ok value -> Constant.truth value
  | Error Already_reported -> true
  | Error (Not_constant | Undefined _) -> false

let either a b =
  match (a, b) with
  | Unreachable, Unreachable -> Unreachable
  | Reachable, _ | _, Reachable -> Reachable

let rec after_stmt : Typed.stmt -> t = function
  | Return _ | Invalid_stmt -> Unreachable
  | Local _ | Assign _ | Expr _ -> Reachable
  | Block body -> after body
  | If { then_; else_; _ } -> either (after then_) (after else_)
  | While { header = { condition; _ }; _ } ->
      if always_true condition then Unreachable else Reachable

and after stmts =
  let is_left stmt =
    match after_stmt stmt with Reachable -> true | Unreachable -> false
  in
  if List.for_all is_left stmts then Reachable else Unreachable
