let of_tree tree =
  let rec go acc (tree : Green.t) =
    List.fold_left
      (fun acc -> function
        | Green.Token t -> t :: acc | Green.Tree t -> go acc t)
      acc tree.children
  in
  List.rev (go [] tree)
