type t = Interface | Implementation

let compare a b =
  match (a, b) with
  | Interface, Interface | Implementation, Implementation -> 0
  | Interface, Implementation -> -1
  | Implementation, Interface -> 1
