open Interface_intf.Types
module Functor_map = Symbol.Application.Functor_map

type t = {
  symbol_of : Symbol.t Symbol.Map.t;
  shown_as : Symbol.t Symbol.Map.t Lazy.t;
      (** what the functor calls each function and variable that an application
          makes *)
}

(* The application, and those that say what the functors of its arguments make. *)
let rec with_given ({ functors; _ } as application : application) =
  application :: of_given functors

and of_given functors =
  Functor_map.bindings functors
  |> List.concat_map (fun (_, ({ application; _ } : given_functor)) ->
      with_given application)

let create { names = { symbol_of; _ }; applications; functors; _ } =
  let add shown_as ({ made; _ } : application) =
    Symbol.Map.fold (fun shown made -> Symbol.Map.add made shown) made shown_as
  in
  let shown_as () =
    List.concat_map
      (fun (_, application) -> with_given application)
      (Symbol.Instance_id.Map.bindings applications)
    @ of_given functors
    |> List.fold ~init:Symbol.Map.empty add
  in
  { symbol_of; shown_as = Lazy.from_fun shown_as }

let next { symbol_of; shown_as } symbol =
  match (Symbol.Map.find_opt symbol symbol_of, Symbol.owner symbol) with
  | (Some _ as next), _ -> next
  | None, (In_file _ | Module_type | Parameter _) -> None
  | None, (Module _ | Functor _ | Application _) ->
      Symbol.Map.find_opt symbol (Lazy.force shown_as)

let real t symbol =
  let rec follow followed symbol =
    match next t symbol with
    | Some next when not (Symbol.Set.mem next followed) ->
        follow (Symbol.Set.add next followed) next
    | Some _ | None -> symbol
  in
  follow (Symbol.Set.singleton symbol) symbol
