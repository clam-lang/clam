(* The end of each module type in braces that is in no other, by its start. These
   do not overlap, so the one that can hold an offset is the last that starts
   before it. *)
type t = Source.Offset.t Source.Offset.Map.t

let of_file (file : Driver.file) =
  let rec outermost bodies node =
    match (Ast.module_type node, Cst.Node.span node) with
    | Some (Mt_body _), Some ({ start; stop } : Source.Span.t) ->
        Source.Offset.Map.add start stop bodies
    | Some (Mt_body _ | Mt_with _ | Mt_path _ | Mt_error _), _ | None, _ ->
        List.fold_left outermost bodies (Cst.Node.child_nodes node)
  in
  outermost Source.Offset.Map.empty (Ast.syntax file.tree)

let holds t offset =
  match
    Source.Offset.Map.find_last_opt
      (fun start -> Source.Offset.compare start offset <= 0)
      t
  with
  | Some (_, stop) -> Source.Offset.compare offset stop < 0
  | None -> false
