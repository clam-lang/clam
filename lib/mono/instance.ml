open Core
module Body_id = Symbol.Body_id

type application = {
  application_id : Symbol.Application.t;
  owner : Symbol.Owner.t;
  becomes : Realized.names;
}

(* What `Lower` made for the body, which [becomes] does not know. *)
let with_new_symbols { owner; becomes; _ } symbols variables =
  let add global_of ({ symbol; _ } : variable) =
    if Symbol.Map.mem symbol global_of then global_of
    else
      let own = Symbol.Supply.make symbols ~owner (Symbol.name symbol) in
      Symbol.Map.add symbol (Realized.Clam_symbol own) global_of
  in
  { becomes with global_of = List.fold ~init:becomes.global_of add variables }

let real_body { application_id; _ } (becomes : Realized.names) id =
  match Body_id.owner id with
  | Functor _ -> Body_id.apply id application_id
  | Parameter _ -> (
      match Body_id.Map.find_opt id becomes.body_of with
      | Some real -> real
      | None -> failwith "a struct of a parameter that the argument has not")
  | File | Module _ | Module_type | Application _ -> id

let mapper application (becomes : Realized.names) : Core_map.mapper =
  let abstract symbol =
    Symbol.Map.find_opt symbol becomes.type_of
    |> Option.value ~default:(Abstract symbol)
  in
  let global = function
    | Native symbol as global -> (
        match Symbol.Map.find_opt symbol becomes.global_of with
        | Some (Clam_symbol real) -> Native real
        | Some (C_global { global; _ }) -> global
        | None -> global)
    | (C_symbol _ | Header_function _ | Header_variable _ | Header_macro _) as
      global ->
        global
  in
  { abstract; body = real_body application becomes; global }

let header (becomes : Realized.names) import =
  match Core_type.imported import with
  | Native symbol -> (
      match Symbol.Map.find_opt symbol becomes.global_of with
      | Some (C_global { header; _ }) -> header
      | Some (Clam_symbol _) | None -> None)
  | C_symbol _ | Header_function _ | Header_variable _ | Header_macro _ -> None

let real_symbol (becomes : Realized.names) symbol =
  match Symbol.Map.find_opt symbol becomes.global_of with
  | Some (Clam_symbol real) -> real
  | Some (C_global _) | None ->
      failwith "a definition of a functor with no symbol in the application"

(* What a C header declares has none. *)
let has_import import =
  match Core_type.imported import with
  | Native _ | C_symbol _ -> true
  | Header_function _ | Header_variable _ | Header_macro _ -> false

(* The structs of the body, as they are in the application. The rest is in
   [known], such as those of the argument. *)
let own_adts { application_id; _ } mapper adts =
  Body_id.Map.fold
    (fun id adt own ->
      match Body_id.owner id with
      | Functor _ ->
          let id = Body_id.apply id application_id in
          Body_id.Map.add id { (Core_map.adt mapper adt) with id } own
      | File | Module _ | Module_type | Parameter _ | Application _ -> own)
    adts Body_id.Map.empty

let make application ~symbols ~known
    ~body:{ file; adts; imports; headers; variables; functions } =
  let becomes = with_new_symbols application symbols variables in
  let mapper = mapper application becomes in
  let variable (v : variable) =
    { (Core_map.variable mapper v) with symbol = real_symbol becomes v.symbol }
  in
  let fn (f : fn) =
    { (Core_map.fn mapper f) with symbol = real_symbol becomes f.symbol }
  in
  let own = own_adts application mapper adts in
  let find id =
    match Body_id.Map.find_opt id own with
    | Some _ as adt -> adt
    | None -> Body_id.Map.find_opt id known.Realized.adts
  in
  let made =
    {
      file;
      adts = own;
      imports =
        List.map (Core_map.import mapper) imports |> List.filter has_import;
      headers = headers @ List.filter_map (header becomes) imports;
      variables = List.map variable variables;
      functions = List.map fn functions;
    }
  in
  { made with adts = Used_adts.in_core ~find made }
