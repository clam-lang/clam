open Typed

let local ({ symbol; slot; _ } : local) =
  (symbol, Ty.drop_outer_restrict slot.ty)

let param ({ symbol; slot } : param) =
  Option.map (fun s -> (s, Ty.drop_outer_restrict slot.ty)) symbol

let bound ({ symbol; ty; _ } : bound) = (symbol, ty)

let rec stmt ({ kind; _ } : stmt) =
  match kind with
  | Local l -> [ local l ]
  | Block body | Do { body; _ } | Loop { body; _ } -> stmts body
  | If { header = h; then_; else_ } -> header h @ stmts then_ @ stmts else_
  | While { header = h; body; _ } -> header h @ stmts body
  | For { init; step; body; _ } -> stmts init @ stmts step @ stmts body
  | Switch { header = h; clauses; _ } ->
      header h @ List.concat_map clause clauses
  | Return { deferred; _ } -> stmts deferred
  | Assign _ | Expr _ | Break _ | Continue _ | Invalid_stmt -> []

and stmts body = List.concat_map stmt body
and header { declared; _ } = List.map local declared

and clause { bound = b; body; _ } =
  List.map bound (Option.to_list b) @ stmts body

let fn { params; body; _ } = List.filter_map param params @ stmts body

let types functions =
  List.concat_map fn functions |> List.to_seq |> Symbol.Map.of_seq
