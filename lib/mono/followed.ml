(* [path] has the same types as [symbols], the last one first. *)
type t = { symbols : Symbol.Set.t; path : Symbol.t list }

let none = { symbols = Symbol.Set.empty; path = [] }

(* The types after [symbol] in [path], in the order in which they were followed,
   and then those in [later]. *)
let rec after symbol later = function
  | last :: _ when Symbol.equal last symbol -> later
  | last :: before -> after symbol (last :: later) before
  | [] -> failwith "a type that was followed and is not on the path"

let add { symbols; path } symbol =
  if Symbol.Set.mem symbol symbols then Error (after symbol [] path)
  else Ok { symbols = Symbol.Set.add symbol symbols; path = symbol :: path }
