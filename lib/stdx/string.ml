include Stdlib.String

let take n s = sub s 0 n
let drop n s = sub s n (length s - n)
let slice ~start ~stop s = sub s start (stop - start)

module Map = Stdlib.Map.Make (Stdlib.String)
module Set = Stdlib.Set.Make (Stdlib.String)
