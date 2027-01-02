module Body_id = Symbol.Body_id

type t = {
  bodies : Attributes.mark Body_id.Map.t;
  abstract : Attributes.mark Symbol.Map.t;
}

let empty = { bodies = Body_id.Map.empty; abstract = Symbol.Map.empty }
let first _ a _ = Some a

let union a b =
  {
    bodies = Body_id.Map.union first a.bodies b.bodies;
    abstract = Symbol.Map.union first a.abstract b.abstract;
  }

let add (ty : Ty.t) mark t =
  match (Ty.body_id ty, Ty.abstract ty) with
  | Some id, _ -> { t with bodies = Body_id.Map.add id mark t.bodies }
  | None, Some symbol ->
      { t with abstract = Symbol.Map.add symbol mark t.abstract }
  | None, None -> failwith "`nodiscard` on a type that is not its own"

(* What an application makes is what the body of the functor has. *)
let find_or_in_functor find unapply key =
  match find key with
  | Some _ as mark -> mark
  | None -> unapply key |> Option.and_then (fun (_, written) -> find written)

let find_body id { bodies; _ } =
  find_or_in_functor
    (fun id -> Body_id.Map.find_opt id bodies)
    Body_id.unapply id

let find_abstract symbol { abstract; _ } =
  find_or_in_functor
    (fun symbol -> Symbol.Map.find_opt symbol abstract)
    Symbol.unapply symbol

let find (ty : Ty.t) t =
  match (Ty.body_id ty, Ty.abstract ty) with
  | Some id, _ -> find_body id t
  | None, Some symbol -> find_abstract symbol t
  | None, None -> None

let instantiate id ~of_ t =
  match find_body of_ t with
  | Some mark -> { t with bodies = Body_id.Map.add id mark t.bodies }
  | None -> t

let filter ~is_own_body ~is_own { bodies; abstract } =
  {
    bodies = Body_id.Map.filter (fun id _ -> is_own_body id) bodies;
    abstract = Symbol.Map.filter (fun symbol _ -> is_own symbol) abstract;
  }
