open Core

(* Each statement is added to the one list. Joining the lists of the parts would
   copy the inner ones again at each level. *)
let all stmts =
  let rec add found stmts = List.fold ~init:found add_stmt stmts
  and add_stmt found ({ kind; _ } as stmt) =
    let found = stmt :: found in
    match kind with
    | If { then_; else_; _ } -> add (add found then_) else_
    | Loop { body; _ } | Labeled (_, body) | Block body -> add found body
    | Declare _ | Assign _ | Read_volatile _ | Write_volatile _ | Call _
    | Break _ | Switch _ | Fail _ | Return _ ->
        found
  in
  List.rev (add [] stmts)
