open Typed

type t = Reachable | Unreachable

let always_true condition =
  match Constant.eval condition with
  | Ok value -> Constant.truth value
  | Error Already_reported -> true
  | Error (Not_constant | Undefined _) -> false

(* Whether a `break` in some statements leaves the loop or `switch` [label]. *)
let rec breaks label stmts = List.exists (stmt_breaks label) stmts

and stmt_breaks label = function
  | Break target -> target = label
  | Block body | While { body; _ } | Do { body; _ } | For { body; _ } ->
      breaks label body
  | If { then_; else_; _ } -> breaks label then_ || breaks label else_
  | Switch { clauses; _ } ->
      List.exists (fun ({ body; _ } : clause) -> breaks label body) clauses
  | Local _ | Assign _ | Expr _ | Return _ | Continue _ | Invalid_stmt -> false

let either a b =
  match (a, b) with
  | Unreachable, Unreachable -> Unreachable
  | Reachable, _ | _, Reachable -> Reachable

let after_loop label ~endless body =
  if endless && not (breaks label body) then Unreachable else Reachable

let is_default = function Default -> true | Value _ -> false

let rec after_stmt = function
  | Return _ | Break _ | Continue _ | Invalid_stmt -> Unreachable
  | Local _ | Assign _ | Expr _ -> Reachable
  | Block body -> after body
  | If { then_; else_; _ } -> either (after then_) (after else_)
  | While { label; header = { condition; _ }; body }
  | Do { label; condition; body } ->
      after_loop label ~endless:(always_true condition) body
  | For { label; condition; body; _ } ->
      let endless = Option.fold ~none:true ~some:always_true condition in
      after_loop label ~endless body
  | Switch { label; clauses; _ } -> after_switch label clauses

(* The end of a clause that falls through is the next one's concern. *)
and after_switch label clauses =
  let is_left { body; ending; _ } =
    breaks label body
    ||
    match (ending, after body) with
    | Leaves, Reachable -> true
    | Leaves, Unreachable | Falls_through, _ -> false
  in
  let has_default =
    List.exists (fun clause -> List.exists is_default clause.cases) clauses
  in
  if has_default && not (List.exists is_left clauses) then Unreachable
  else Reachable

and after stmts =
  let is_left stmt =
    match after_stmt stmt with Reachable -> true | Unreachable -> false
  in
  if List.for_all is_left stmts then Reachable else Unreachable
