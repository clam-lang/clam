module Offsets = Map.Make (Int)

(* The end of each module type in braces that is in no other, by its start. These
   do not overlap, so the one that can hold an offset is the last that starts
   before it. *)
type t = int Offsets.t

let of_file (file : Driver.file) =
  let rec outermost bodies node =
    match (Ast.module_type node, Cst.Node.span node) with
    | Some (Mt_body _), Some ({ start; stop } : Source.Span.t) ->
        Offsets.add start stop bodies
    | Some (Mt_body _ | Mt_with _ | Mt_path _ | Mt_error _), _ | None, _ ->
        List.fold_left outermost bodies (Cst.Node.child_nodes node)
  in
  outermost Offsets.empty (Ast.syntax file.tree)

let holds t offset =
  match Offsets.find_last_opt (fun start -> start <= offset) t with
  | Some (_, stop) -> offset < stop
  | None -> false
