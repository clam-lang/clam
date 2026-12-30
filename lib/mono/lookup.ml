open Core
module Symbols = Symbol.Map
module Body_id = Symbol.Body_id
module Module_id = Symbol.Module_id
module Ids = Module_id.Set
module Instance_id = Symbol.Instance_id

type error =
  | Defined_as_itself of Module_id.t * string list
  | Type_defined_as_itself of Symbol.t
  | Argument_defined_as_itself of Symbol.Application.argument
  | Not_available of Module_id.t

exception Failed of error

module Applications = Symbol.Application.Map

type made = { application : Realized.application; declared : Symbol.t }

type t = {
  implementation : Module_id.t -> Realized.t option;
  mutable known : Realized.t;
  mutable asked : Ids.t;  (** the modules whose implementation is in [known] *)
  mutable made : made Symbols.t;
      (** for a function or a variable of an application, as `a::holds`, what
          the functor calls it *)
  mutable applications : Realized.application Applications.t;
}

(* Adds the applications in [realized] to those that are found by what they
   make. *)
let index_applications t ({ applications; _ } : Realized.t) =
  Instance_id.Map.iter
    (fun _ (application : Realized.application) ->
      t.applications <-
        Applications.add application.application_id application t.applications;
      Symbols.iter
        (fun declared symbol ->
          t.made <- Symbols.add symbol { application; declared } t.made)
        application.made)
    applications

let create known ~implementation ~own =
  let t =
    {
      implementation;
      known;
      asked = Ids.singleton own;
      made = Symbols.empty;
      applications = Applications.empty;
    }
  in
  index_applications t known;
  t

let ask t module_id =
  match t.implementation module_id with
  | Some realized ->
      t.asked <- Ids.add module_id t.asked;
      t.known <- Realized.union t.known realized;
      index_applications t realized
  | None -> raise (Failed (Not_available module_id))

let of_what_was_read t = { t with implementation = Fun.const None }

let application t instance_id =
  Instance_id.Map.find_opt instance_id t.known.applications

(* The next step from something of [module_id], or [None] at the end. Every part
   of a module that was given a module type stands for something, which its
   implementation says if its interface does not. So it is with a functor that the
   `.clmi` declares, whose names stand for those of the body. The names of a
   parameter in the body stand for those of the parameter in the `.clmi`. Any
   other parameter stands for nothing before the functor is applied. *)
let rec next t module_id (owner : Symbol.Owner.t) find =
  match (find t.known, owner) with
  | (Some _ as next), _ -> next
  | None, (File | Module_type) -> None
  | None, (Parameter _ | Functor { path = []; _ })
    when Ids.mem module_id t.asked
         || not (Ids.mem module_id t.known.declare_functors) ->
      None
  | None, Application _ -> failwith "a part of an application"
  | None, (Module _ | Functor _) when Ids.mem module_id t.asked ->
      failwith "a part of a module that stands for nothing"
  | None, (Module _ | Functor _ | Parameter _) ->
      ask t module_id;
      next t module_id owner find

let next_of_symbol t symbol find =
  next t (Symbol.module_id symbol) (Symbol.owner symbol) find

let next_type t symbol =
  next_of_symbol t symbol (fun { names; _ } ->
      Symbols.find_opt symbol names.type_of)

let next_global t symbol =
  next_of_symbol t symbol (fun { names; _ } ->
      Symbols.find_opt symbol names.global_of)

let next_body t id =
  next t (Body_id.module_id id) (Body_id.owner id) (fun { names; _ } ->
      Body_id.Map.find_opt id names.body_of)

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

(* The application [id], which can have been written with other names for its
   arguments. *)
let find_application t id =
  match Applications.find_opt id t.applications with
  | Some application -> application
  | None -> (
      Applications.iter
        (fun written application ->
          let real = with_real_arguments_of t written in
          t.applications <- Applications.add real application t.applications)
        t.applications;
      let real = with_real_arguments_of t id in
      match Applications.find_opt real t.applications with
      | Some application -> application
      | None -> failwith "an application that was not read")

type in_functor =
  | Defined_there of Symbol.t
  | Of_parameter of Symbol.t
  | Outside of Realized.real_global

(* What [symbol] is, as far as the functor that it is in can say. *)
let rec global_in_functor t symbol =
  match Symbol.owner symbol with
  | Parameter _ -> Of_parameter symbol
  | File | Module _ | Module_type | Application _ ->
      Outside (Clam_symbol symbol)
  | Functor _ -> (
      match next_global t symbol with
      | Some (Clam_symbol other) -> global_in_functor t other
      | Some (C_global _ as global) -> Outside global
      | None -> Defined_there symbol)

let nothing_for_parameter symbol =
  Format.kasprintf failwith "the argument has nothing for `%a`" Symbol.pp symbol

type global = { global : Core.global; header : C_include.entity option }

let rec global_from t ~seen symbol =
  let follow = real_global_from t ~seen:(add_symbol symbol seen) in
  let itself = { global = Native symbol; header = None } in
  match Symbols.find_opt symbol t.made with
  | Some { application; declared } ->
      real_global_in_application t application declared
      |> Option.fold ~none:itself ~some:follow
  | None -> next_global t symbol |> Option.fold ~none:itself ~some:follow

and real_global_from t ~seen : Realized.real_global -> global = function
  | Clam_symbol symbol -> global_from t ~seen symbol
  | C_global { global; header } -> { global; header }

(* [None] for what the application makes itself.

   A user of a functor that the `.clmi` declares gives an argument for the
   parameter there, which the definition can call something else. So if the
   application has nothing for a name of a parameter, that leads to another:

     coll.clmi   module cell(elem : Ord) : CellOf;
     coll.clm    module cell(e : Ord) { ... }        e::Key     --->  elem::Key
     main.clm    module a = coll::cell(int_ord);     elem::Key  --->  int

   An application in `coll.clm` has something for `e::Key` itself. The same goes
   for the types and the structs below. *)
and real_global_in_application t ({ arguments; _ } as application) symbol =
  match global_in_functor t symbol with
  | Defined_there _ -> None
  | Outside global -> Some global
  | Of_parameter symbol -> (
      match
        (Symbols.find_opt symbol arguments.global_of, next_global t symbol)
      with
      | (Some _ as argument), _ -> argument
      | None, Some (Clam_symbol other) ->
          real_global_in_application t application other
      | None, (Some (C_global _) as global) -> global
      | None, None -> nothing_for_parameter symbol)

let global t = global_from t ~seen:Symbol.Set.empty

let global_in_application t application symbol =
  real_global_in_application t application symbol
  |> Option.map (real_global_from t ~seen:Symbol.Set.empty)

let rec body_from t ~seen id =
  match Body_id.unapply id with
  | Some (application_id, written) ->
      body_in_application t ~seen:(add_body id seen) application_id written
  | None -> (
      match next_body t id with
      | Some other -> body_from t ~seen:(add_body id seen) other
      | None -> id)

(* What the struct [id], which the functor of [application_id] has, is in that
   application. *)
and body_in_application t ~seen application_id id =
  match Body_id.owner id with
  | File | Module _ | Module_type | Application _ -> body_from t ~seen id
  | Functor _ -> (
      match next_body t id with
      | Some other -> body_in_application t ~seen application_id other
      | None -> Body_id.apply id (with_real_arguments_of t application_id))
  | Parameter _ -> (
      let { Realized.arguments; _ } = find_application t application_id in
      match (Body_id.Map.find_opt id arguments.body_of, next_body t id) with
      | Some argument, _ -> body_from t ~seen argument
      | None, Some other -> body_in_application t ~seen application_id other
      | None, None ->
          failwith "a struct of a parameter that the argument has not")

let mapped_global global = function
  | Native symbol ->
      let { global; header = _ } = global symbol in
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
  let followed symbol =
    if Symbol.Set.mem symbol seen then
      raise (Failed (Type_defined_as_itself symbol))
    else Symbol.Set.add symbol seen
  in
  let abstract symbol =
    match Symbol.unapply symbol with
    | Some (application_id, written) ->
        type_in_application t ~seen:(followed symbol) application_id written
    | None -> (
        match next_type t symbol with
        | Some ty -> Core_map.ty (mapper_from t ~seen:(followed symbol)) ty
        | None -> Abstract symbol)
  in
  {
    abstract;
    body = body_from t ~seen:Body_id.Set.empty;
    global = mapped_global (global t);
  }

(* What the type [symbol], which the functor of [application_id] has, is in that
   application. *)
and type_in_application t ~seen application_id symbol =
  match Symbol.owner symbol with
  | File | Module _ | Module_type | Application _ ->
      (mapper_from t ~seen).abstract symbol
  | Functor _ -> (
      match next_type t symbol with
      | Some ty -> Core_map.ty (types_in_application t ~seen application_id) ty
      | None -> failwith "a type of a functor that stands for nothing")
  | Parameter _ -> (
      let { Realized.arguments; _ } = find_application t application_id in
      match (Symbols.find_opt symbol arguments.type_of, next_type t symbol) with
      | Some argument, _ -> Core_map.ty (mapper_from t ~seen) argument
      | None, Some ty ->
          Core_map.ty (types_in_application t ~seen application_id) ty
      | None, None -> nothing_for_parameter symbol)

and types_in_application t ~seen application_id : Core_map.mapper =
  {
    abstract = type_in_application t ~seen application_id;
    body = body_in_application t ~seen:Body_id.Set.empty application_id;
    global = Fun.id;
  }

let mapper t = mapper_from t ~seen:Symbol.Set.empty

let mapper_of_application t application_id ~global =
  {
    (types_in_application t ~seen:Symbol.Set.empty application_id) with
    global = mapped_global global;
  }

(* The members of a struct that a functor makes are those that the body has. *)
let adt t id =
  let members id mapper =
    Body_id.Map.find_opt id t.known.adts |> Option.map (Core_map.adt mapper)
  in
  match Body_id.unapply id with
  | None -> members id (mapper t)
  | Some (application_id, written) ->
      types_in_application t ~seen:Symbol.Set.empty application_id
      |> members written
      |> Option.map (fun (adt : adt) -> { adt with id })

(* The types come last. In a circle of modules, all that is in them goes round,
   and the error then names the module if it has more than types. *)
let follow_all_of t module_id =
  let is_own symbol = Module_id.equal module_id (Symbol.module_id symbol) in
  let { Realized.names = { type_of; body_of; global_of }; applications; _ } =
    t.known
  in
  Body_id.Map.iter
    (fun id _ ->
      if Module_id.equal module_id (Body_id.module_id id) then
        ignore ((mapper t).body id))
    body_of;
  Symbols.iter
    (fun symbol _ -> if is_own symbol then ignore (global t symbol))
    global_of;
  Instance_id.Map.iter
    (fun instance ({ made; _ } : Realized.application) ->
      if Module_id.equal module_id (Instance_id.module_id instance) then
        Symbols.iter (fun _ symbol -> ignore (global t symbol)) made)
    applications;
  Symbols.iter
    (fun symbol _ -> if is_own symbol then ignore ((mapper t).abstract symbol))
    type_of
