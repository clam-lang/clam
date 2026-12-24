let of_tree tree =
  let rec go acc (tree : Green.t) =
    tree.children
    |> List.fold ~init:acc (fun acc -> function
      | Green.Token t -> t :: acc
      | Green.Tree t -> go acc t)
  in
  List.rev (go [] tree)
