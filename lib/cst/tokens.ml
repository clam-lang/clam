let of_tree tree =
  let rec go acc (tree : Green.t) =
    tree.children
    |> List.fold ~init:acc (fun acc -> function
      | Green.Token t -> t :: acc
      | Green.Tree t -> go acc t)
  in
  List.rev (go [] tree)

let lossless tokens tree =
  of_tree tree = List.filter (fun (t : Token.t) -> t.kind <> Token.Eof) tokens
