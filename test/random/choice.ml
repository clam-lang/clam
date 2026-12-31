let below = Random.State.int

let one_of random choices =
  List.nth choices (below random (List.length choices))

let happens random ~percent = below random 100 < percent

let rec shuffled random = function
  | [] -> []
  | items ->
      let chosen = below random (List.length items) in
      let before, rest =
        List.partition_map
          (fun (i, item) -> if i = chosen then Left item else Right item)
          (List.mapi (fun i item -> (i, item)) items)
      in
      before @ shuffled random rest
