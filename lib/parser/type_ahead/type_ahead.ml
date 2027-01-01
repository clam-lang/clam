type shape = Type_only | Name_like | Call_like | Operator_like
type reading = Shape of shape | Awaits_operand
type part = { stop : int; reading : reading }
type t = (int, part option) Hashtbl.t

let create () = Hashtbl.create 64

let scan_once t position scan =
  match Hashtbl.find_opt t position with
  | Some found -> found
  | None ->
      let found = scan () in
      Hashtbl.add t position found;
      found
