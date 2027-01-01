let below = Random.State.int

(* A random program has a few choices at each step. *)
let one_of random choices =
  (List.nth [@alert "-slow_search"]) choices
    (below random ((List.length [@alert "-slow_search"]) choices))

let happens random ~percent = below random 100 < percent

let rec shuffled random = function
  | [] -> []
  | items ->
      (* A random program has a few items to shuffle. *)
      let chosen = below random ((List.length [@alert "-slow_search"]) items) in
      let before, rest =
        List.partition_map
          (fun (i, item) -> if i = chosen then Left item else Right item)
          (List.mapi (fun i item -> (i, item)) items)
      in
      before @ shuffled random rest
