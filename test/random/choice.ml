let below = Random.State.int

let one_of random choices =
  List.nth choices (below random (List.length choices))

let happens random ~percent = below random 100 < percent
