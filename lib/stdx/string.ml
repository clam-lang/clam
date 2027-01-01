include Stdlib.String

let take n s = sub s 0 n
let drop n s = sub s n (length s - n)
let slice ~start ~stop s = sub s start (stop - start)

let find ~from part s =
  let length = length part in
  let rec at start =
    if start + length > Stdlib.String.length s then None
    else if equal (sub s start length) part then Some start
    else at (start + 1)
  in
  at from

module Map = Stdlib.Map.Make (Stdlib.String)
module Set = Stdlib.Set.Make (Stdlib.String)
