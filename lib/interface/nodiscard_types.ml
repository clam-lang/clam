type t = {
  bodies : Attributes.mark Body_marks.t;
  abstract : Attributes.mark Symbol.Map.t;
}

let empty = { bodies = Body_marks.empty; abstract = Symbol.Map.empty }

let union a b =
  {
    bodies = Body_marks.union a.bodies b.bodies;
    abstract = Symbol.Map.union (fun _ a _ -> Some a) a.abstract b.abstract;
  }

let add (ty : Ty.t) mark t =
  match (Ty.body_id ty, Ty.abstract ty) with
  | Some id, _ -> { t with bodies = Body_marks.add id mark t.bodies }
  | None, Some symbol ->
      { t with abstract = Symbol.Map.add symbol mark t.abstract }
  | None, None -> failwith "`nodiscard` on a type that is not its own"

(* As in [Body_marks.find]. *)
let find_abstract symbol { abstract; _ } =
  match Symbol.Map.find_opt symbol abstract with
  | Some _ as mark -> mark
  | None ->
      Symbol.unapply symbol
      |> Option.and_then (fun (_, written) ->
          Symbol.Map.find_opt written abstract)

let find (ty : Ty.t) t =
  match (Ty.body_id ty, Ty.abstract ty) with
  | Some id, _ -> Body_marks.find id t.bodies
  | None, Some symbol -> find_abstract symbol t
  | None, None -> None

let instantiate id ~of_ t =
  { t with bodies = Body_marks.instantiate id ~of_ t.bodies }

let filter ~is_own_body ~is_own { bodies; abstract } =
  {
    bodies = Body_marks.filter is_own_body bodies;
    abstract = Symbol.Map.filter (fun symbol _ -> is_own symbol) abstract;
  }
