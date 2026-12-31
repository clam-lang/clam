module Member_map = Map.Make (struct
  type t = Ty.Body_id.t * int

  let compare (body_a, index_a) (body_b, index_b) =
    match Ty.Body_id.compare body_a body_b with
    | 0 -> Int.compare index_a index_b
    | order -> order
end)

type t = {
  next : int;
  symbols : int Symbol.Map.t;
  functors : int Symbol.Application.Functor_map.t;
  members : int Member_map.t;
  modules : int Modules.Module_map.t;
  module_types : int Modules.Module_type_map.t;
}

let empty =
  {
    next = 0;
    symbols = Symbol.Map.empty;
    functors = Symbol.Application.Functor_map.empty;
    members = Member_map.empty;
    modules = Modules.Module_map.empty;
    module_types = Modules.Module_type_map.empty;
  }

(* The number that was [found], or else the next one, which [add] records. *)
let found_or_next t found ~add =
  match found with
  | Some number -> (number, t)
  | None -> (t.next, add t.next { t with next = t.next + 1 })

let number t (referent : Referent.t) =
  match referent with
  | Symbol symbol ->
      found_or_next t (Symbol.Map.find_opt symbol t.symbols)
        ~add:(fun number t ->
          { t with symbols = Symbol.Map.add symbol number t.symbols })
  | Functor functor_ ->
      found_or_next t
        (Symbol.Application.Functor_map.find_opt functor_ t.functors)
        ~add:(fun number t ->
          {
            t with
            functors =
              Symbol.Application.Functor_map.add functor_ number t.functors;
          })
  | Member { body_id; index; _ } ->
      found_or_next t
        (Member_map.find_opt (body_id, index) t.members)
        ~add:(fun number t ->
          { t with members = Member_map.add (body_id, index) number t.members })
  | Module { module_; _ } ->
      found_or_next t (Modules.Module_map.find_opt module_ t.modules)
        ~add:(fun number t ->
          { t with modules = Modules.Module_map.add module_ number t.modules })
  | Module_type { declares; _ } ->
      found_or_next t (Modules.Module_type_map.find_opt declares t.module_types)
        ~add:(fun number t ->
          {
            t with
            module_types =
              Modules.Module_type_map.add declares number t.module_types;
          })
