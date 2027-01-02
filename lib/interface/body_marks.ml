module Body_id = Symbol.Body_id

type 'a t = 'a Body_id.Map.t

let empty = Body_id.Map.empty
let union a b = Body_id.Map.union (fun _ a _ -> Some a) a b
let add = Body_id.Map.add

(* What an application makes is what the body of the functor has. *)
let find id t =
  match Body_id.Map.find_opt id t with
  | Some _ as mark -> mark
  | None ->
      Body_id.unapply id
      |> Option.and_then (fun (_, written) -> Body_id.Map.find_opt written t)

let instantiate id ~of_ t =
  match find of_ t with Some mark -> add id mark t | None -> t

let filter is_own t = Body_id.Map.filter (fun id _ -> is_own id) t
