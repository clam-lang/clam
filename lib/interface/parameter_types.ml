module Body_id = Symbol.Body_id

type t = {
  loaded : Modules.Loaded.t;
  pairs : Modules.paired list;
  type_of : Symbol.t -> Ty.slot;
  body_of : Body_id.t -> Body_id.t option;
}

type part = Abstract_type of Symbol.t | Body of Body_id.t
type found = Same_parts | Type of Ty.slot | Missing of part

let is_parameter : Symbol.Owner.t -> bool = function
  | Parameter _ -> true
  | In_file _ | Module _ | Module_type | Functor _ | Application _ -> false

(* What [ty] is itself, and not what is in it: nothing for a `Key*`. *)
let part_of (ty : Ty.t) =
  match (ty, Ty.body_id ty) with
  | Abstract symbol, _ when is_parameter (Symbol.owner symbol) ->
      Some (Abstract_type symbol)
  | _, Some id when is_parameter (Body_id.owner id) -> Some (Body id)
  | _ -> None

(* Each part that [ty] is made of, with the type that the part is. *)
let parts_in ty =
  let parts = ref [] in
  let whole ty =
    Option.iter (fun part -> parts := (ty, part) :: !parts) (part_of ty);
    None
  in
  let abstract symbol = Ty.mutable_ (Abstract symbol) in
  ignore (Ty.substitute { whole; abstract; body = Fun.id } (Ty.mutable_ ty));
  !parts

let types_of module_ =
  Modules.entities module_
  |> List.filter_map (fun ({ symbol; kind; _ } : Modules.entity) ->
      match kind with
      | Type -> Some symbol
      | Function | Variable | Constant -> None)

let is_called name symbol =
  Option.exists (String.equal (Symbol.name symbol)) name

(* What the definition has for a name that stands for exactly [ty] in the
   interface. If there are several, the one that is called [preferred] counts. *)
let by_a_name_for t ?preferred ty =
  let is_preferred (symbol, _) = is_called preferred symbol in
  let stands_for_it (symbol, _) =
    let declared = (t.type_of symbol).ty in
    Ty.agrees declared ty && not (Ty.is_error declared)
  in
  let names =
    t.pairs
    |> List.concat_map (fun ({ declared; other; _ } : Modules.paired) ->
        types_of declared
        |> List.filter_map (fun symbol ->
            Modules.symbol_in other symbol
            |> Option.map (fun own -> (symbol, own))))
    |> List.filter stands_for_it
  in
  match (List.find_opt is_preferred names, names) with
  | Some (_, own), _ | None, (_, own) :: _ -> Some (t.type_of own)
  | None, [] -> None

let of_part t ty part =
  let named, has_it =
    match part with
    | Abstract_type symbol -> (
        match Modules.counterpart t.pairs symbol with
        | Some own -> (Some (t.type_of own), true)
        | None -> (by_a_name_for t ty, false))
    | Body id ->
        ( by_a_name_for t ?preferred:(Body_id.name id) ty,
          Option.is_some (t.body_of id) )
  in
  match (named, has_it) with
  | Some slot, _ -> Type slot
  | None, true -> Same_parts
  | None, false -> Missing part

let find t ty =
  let is_missing (ty, part) =
    match of_part t ty part with
    | Missing _ -> true
    | Same_parts | Type _ -> false
  in
  match part_of ty with
  | Some part -> of_part t ty part
  | None when List.exists is_missing (parts_in ty) ->
      by_a_name_for t ty
      |> Option.fold ~none:Same_parts ~some:(fun slot -> Type slot)
  | None -> Same_parts

(* It can be in a module that the definition leaves out. *)
let name_of_body t id =
  let is_in symbol =
    parts_in (t.type_of symbol).ty
    |> List.exists (fun (_, part) ->
        match part with
        | Body other -> Body_id.equal id other
        | Abstract_type _ -> false)
  in
  let names =
    t.pairs
    |> List.filter (fun ({ path; _ } : Modules.paired) -> List.is_empty path)
    |> List.concat_map (fun ({ declared; _ } : Modules.paired) ->
        Modules.pair_with ~loaded:t.loaded declared declared)
    |> List.concat_map (fun ({ declared; _ } : Modules.paired) ->
        types_of declared)
    |> List.filter is_in
  in
  match (List.find_opt (is_called (Body_id.name id)) names, names) with
  | Some symbol, _ | None, symbol :: _ -> symbol
  | None, [] -> failwith "a struct of a parameter that no type there has"

let name t = function
  | Abstract_type symbol -> symbol
  | Body id -> name_of_body t id
