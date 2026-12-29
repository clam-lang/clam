open Core
module Symbols = Symbol.Map
module Body_id = Symbol.Body_id
module Module_id = Symbol.Module_id
module Ids = Set.Make (Module_id)

type error =
  | Defined_as_itself of Module_id.t * string list
  | Type_defined_as_itself of Symbol.t
  | Not_available of Module_id.t

exception Failed of error

type t = {
  implementation : Module_id.t -> Realized.t option;
  mutable known : Realized.t;
  mutable asked : Ids.t;  (** the modules whose implementation is in [known] *)
}

let create known ~implementation ~own =
  { implementation; known; asked = Ids.singleton own }

let union (a : Realized.t) (b : Realized.t) : Realized.t =
  let first _ a _ = Some a in
  {
    type_of = Symbols.union first a.type_of b.type_of;
    body_of = Body_id.Map.union first a.body_of b.body_of;
    global_of = Symbols.union first a.global_of b.global_of;
    adts = Body_id.Map.union first a.adts b.adts;
  }

let ask t module_id =
  match t.implementation module_id with
  | Some realized ->
      t.asked <- Ids.add module_id t.asked;
      t.known <- union t.known realized
  | None -> raise (Failed (Not_available module_id))

(* The next step from something of [module_id], or [None] at the end. Every part
   of a module that was given a module type stands for something, which its
   implementation says if its interface does not. A parameter of a functor stands
   for nothing before the functor is applied. *)
let rec next t module_id (owner : Symbol.Owner.t) find =
  match (find t.known, owner) with
  | Some next, _ -> Some next
  | None, (File | Module_type | Parameter _ | Functor { path = []; _ }) -> None
  | None, (Module _ | Functor _) when Ids.mem module_id t.asked ->
      failwith "a part of a module that stands for nothing"
  | None, Application _ ->
      failwith "a type of an application, which there is no code for yet"
  | None, (Module _ | Functor _) ->
      ask t module_id;
      next t module_id owner find

let next_of_symbol t symbol find =
  next t (Symbol.module_id symbol) (Symbol.owner symbol) (fun known ->
      Symbols.find_opt symbol (find known))

let next_of_body t id =
  next t (Body_id.module_id id) (Body_id.owner id) (fun known ->
      Body_id.Map.find_opt id known.body_of)

let defined_as_itself module_id owner =
  Failed (Defined_as_itself (module_id, Symbol.Owner.path owner))

(* The functions below follow a name to its end. [seen] are the names that led
   to this one, and to come to one of them again is an error:

     a::s   ---->   b::t   ---->   a::s *)
let add_symbol symbol seen =
  if Symbol.Set.mem symbol seen then
    raise (defined_as_itself (Symbol.module_id symbol) (Symbol.owner symbol))
  else Symbol.Set.add symbol seen

let add_body id seen =
  if Body_id.Set.mem id seen then
    raise (defined_as_itself (Body_id.module_id id) (Body_id.owner id))
  else Body_id.Set.add id seen

let rec body_from t ~seen id =
  match next_of_body t id with
  | Some other -> body_from t ~seen:(add_body id seen) other
  | None -> id

let body t = body_from t ~seen:Body_id.Set.empty

let rec global_from t ~seen symbol =
  match next_of_symbol t symbol (fun known -> known.global_of) with
  | Some (Clam_symbol other) ->
      global_from t ~seen:(add_symbol symbol seen) other
  | Some (C_global { global; header }) -> (global, header)
  | None -> (Native symbol, None)

let global t = global_from t ~seen:Symbol.Set.empty

let mapped_global t = function
  | Native symbol ->
      let global, _ = global t symbol in
      global
  | (C_symbol _ | Header_function _ | Header_variable _ | Header_macro _) as
    global ->
      global

(* [Core_map] does not go through what [abstract] gives it, so this does. Say
   `t::Item` is an `s::Item*`, and `s::Item` is an `int`:

     t::Item   ->   s::Item*   ->   int*

   If `s::Item` led back to `t::Item`, the type would be defined as itself. That
   can be so without the modules being each other, so the error names the type. *)
let rec mapper_from t ~seen : Core_map.mapper =
  let abstract symbol =
    match next_of_symbol t symbol (fun known -> known.type_of) with
    | Some _ when Symbol.Set.mem symbol seen ->
        raise (Failed (Type_defined_as_itself symbol))
    | Some ty ->
        Core_map.ty (mapper_from t ~seen:(Symbol.Set.add symbol seen)) ty
    | None -> Abstract symbol
  in
  { abstract; body = body t; global = mapped_global t }

let mapper t = mapper_from t ~seen:Symbol.Set.empty
let adt t id = Body_id.Map.find_opt id t.known.adts

(* The types come last. In a circle of modules, all that is in them goes round,
   and the error then names the module if it has more than types. *)
let follow_all_of t module_id =
  let is_own symbol = Module_id.equal module_id (Symbol.module_id symbol) in
  let { type_of; body_of; global_of; _ } : Realized.t = t.known in
  Body_id.Map.iter
    (fun id _ ->
      if Module_id.equal module_id (Body_id.module_id id) then
        ignore (body t id))
    body_of;
  Symbols.iter
    (fun symbol _ -> if is_own symbol then ignore (global t symbol))
    global_of;
  Symbols.iter
    (fun symbol _ -> if is_own symbol then ignore ((mapper t).abstract symbol))
    type_of
