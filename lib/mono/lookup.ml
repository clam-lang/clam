open Core
module Symbols = Symbol.Map
module Body_id = Symbol.Body_id
module Module_id = Symbol.Module_id
module Ids = Set.Make (Module_id)
module Instance_id = Symbol.Instance_id

type error =
  | Defined_as_itself of Module_id.t * string list
  | Type_defined_as_itself of Symbol.t
  | Argument_defined_as_itself of Symbol.Application.argument
  | Not_available of Module_id.t

exception Failed of error

type t = {
  implementation : Module_id.t -> Realized.t option;
  mutable known : Realized.t;
  mutable asked : Ids.t;  (** the modules whose implementation is in [known] *)
}

let create known ~implementation ~own =
  { implementation; known; asked = Ids.singleton own }

let ask t module_id =
  match t.implementation module_id with
  | Some realized ->
      t.asked <- Ids.add module_id t.asked;
      t.known <- Realized.union t.known realized
  | None -> raise (Failed (Not_available module_id))

(* What is known of a name. *)
type 'a step = Stands_for of 'a | Itself | Not_said

let step_of_option = function Some next -> Stands_for next | None -> Not_said

(* The next step from something of [module_id], or [None] at the end. Every part
   of a module that was given a module type stands for something, which its
   implementation says if its interface does not. A parameter of a functor stands
   for nothing before the functor is applied.

   A type of an application is known with it: whoever names the type has read
   the module with the application. *)
let rec next t module_id (owner : Symbol.Owner.t) find =
  match (find t.known, owner) with
  | Stands_for next, _ -> Some next
  | Itself, _
  | ( Not_said,
      ( File | Module_type | Parameter _
      | Functor { path = []; _ }
      | Application { path = []; _ } ) ) ->
      None
  | Not_said, Application { path = _ :: _; _ } ->
      failwith "a part of an application that stands for nothing"
  | Not_said, (Module _ | Functor _) when Ids.mem module_id t.asked ->
      failwith "a part of a module that stands for nothing"
  | Not_said, (Module _ | Functor _) ->
      ask t module_id;
      next t module_id owner find

let next_of_symbol t symbol find =
  next t (Symbol.module_id symbol) (Symbol.owner symbol) find

let next_type t symbol =
  next_of_symbol t symbol (fun { names; _ } ->
      Symbols.find_opt symbol names.type_of |> step_of_option)

let next_global t symbol =
  next_of_symbol t symbol (fun { names; made; _ } ->
      if Symbol.Set.mem symbol made then Itself
      else Symbols.find_opt symbol names.global_of |> step_of_option)

let next_body t id =
  next t (Body_id.module_id id) (Body_id.owner id) (fun { names; _ } ->
      Body_id.Map.find_opt id names.body_of |> step_of_option)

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

let rec argument_from t ~seen (written : Symbol.Application.argument) =
  match written.identity with
  | File _ | C_headers _ -> written
  | Module instance -> (
      let module_id = Instance_id.module_id instance in
      match Instance_id.Map.find_opt instance t.known.argument_of with
      | None -> written
      | Some (Some _) when Instance_id.Set.mem instance seen ->
          raise (Failed (Argument_defined_as_itself written))
      | Some (Some real) ->
          argument_from t ~seen:(Instance_id.Set.add instance seen) real
      | Some None when Ids.mem module_id t.asked ->
          failwith "a declared module that its implementation does not define"
      | Some None ->
          ask t module_id;
          argument_from t ~seen written)

let with_real_arguments_of t ({ functor_; arguments } : Symbol.Application.t) :
    Symbol.Application.t =
  {
    functor_;
    arguments = List.map (argument_from t ~seen:Instance_id.Set.empty) arguments;
  }

let applied_body t id =
  Body_id.application id
  |> Option.fold ~none:id ~some:(fun application ->
      Body_id.apply id (with_real_arguments_of t application))

let applied_symbol t symbol =
  Symbol.application symbol
  |> Option.fold ~none:symbol ~some:(fun application ->
      Symbol.apply symbol (with_real_arguments_of t application))

let rec body_from t ~seen id =
  match next_body t id with
  | Some other -> body_from t ~seen:(add_body id seen) other
  | None -> applied_body t id

let body t = body_from t ~seen:Body_id.Set.empty

let rec global_from t ~seen symbol =
  match next_global t symbol with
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
    match next_type t symbol with
    | Some _ when Symbol.Set.mem symbol seen ->
        raise (Failed (Type_defined_as_itself symbol))
    | Some ty ->
        Core_map.ty (mapper_from t ~seen:(Symbol.Set.add symbol seen)) ty
    | None -> Abstract (applied_symbol t symbol)
  in
  { abstract; body = body t; global = mapped_global t }

let mapper t = mapper_from t ~seen:Symbol.Set.empty

let with_real_arguments t adts =
  let add id (adt : adt) real =
    let id = applied_body t id in
    if Body_id.Map.mem id real then real
    else Body_id.Map.add id { adt with id } real
  in
  Body_id.Map.fold add adts adts

let adt t id =
  match (Body_id.Map.find_opt id t.known.adts, Body_id.application id) with
  | (Some _ as adt), _ -> adt
  | None, None -> None
  | None, Some _ ->
      t.known <- { t.known with adts = with_real_arguments t t.known.adts };
      Body_id.Map.find_opt id t.known.adts

(* The types come last. In a circle of modules, all that is in them goes round,
   and the error then names the module if it has more than types. *)
let follow_all_of t module_id =
  let is_own symbol = Module_id.equal module_id (Symbol.module_id symbol) in
  let { Realized.names = { type_of; body_of; global_of }; _ } = t.known in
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
