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
  | Applied_in_own_body of {
      at : Instance_id.t;
      circle : Symbol.Application.functor_ list;
    }

exception Failed of error

module Applications = Symbol.Application.Map
module Functors = Symbol.Application.Functor_map

type application = {
  application : Realized.application;
  shown : Symbol.t Symbols.t Lazy.t;
}

type made = { application : application; declared : Symbol.t }

type arguments = {
  type_of : ty Symbols.t;
  body_of : Body_id.t Body_id.Map.t;
  argument_of : Symbol.Application.argument Instance_id.Map.t;
}
(** What the names, structs and modules of the parameters are, for the types
    that an application makes. *)

type in_body = { instance_id : Instance_id.t; application : application }

type t = {
  implementation : Module_id.t -> Realized.t option;
  mutable known : Realized.t;
  mutable asked : Ids.t;  (** the modules whose implementation is in [known] *)
  mutable made : made Symbols.t;
      (** for a function or a variable of an application, as `a::holds`, what
          the functor calls it *)
  mutable applications : arguments Applications.t;
  mutable without_real_arguments : Symbol.Application.t list;
      (** those in [applications] that are only there as they are written *)
  mutable in_bodies : in_body list Functors.t;
      (** the applications in the body of each functor, the last one first *)
}

let add_application t application_id arguments =
  t.applications <- Applications.add application_id arguments t.applications;
  t.without_real_arguments <- application_id :: t.without_real_arguments

type in_functor =
  | Defined_there of Symbol.t
  | Of_parameter of Symbol.t
  | Outside of Realized.real_global

let nothing_for_parameter symbol =
  Format.kasprintf failwith "the argument has nothing for `%a`" Symbol.pp symbol

let no_struct_for_parameter () =
  failwith "a struct of a parameter that the argument has not"

(* The next step from something of [module_id], or [None] at the end. Every part
   of a module that was given a module type stands for something, which its
   implementation says if its interface does not. So it is with a functor that the
   `.clmi` declares, whose names stand for those of the body. The names of a
   parameter in the body stand for those of the parameter in the `.clmi`. Any
   other parameter stands for nothing before the functor is applied. *)
let rec next : type a.
    t -> Module_id.t -> Symbol.Owner.t -> (Realized.t -> a option) -> a option =
 fun t module_id owner find ->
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

(* Asks the implementation of [module_id] what it knows. *)
and ask t module_id =
  match t.implementation module_id with
  | Some realized ->
      let is_new instance _ =
        not (Instance_id.Map.mem instance t.known.applications)
      in
      let applications = Instance_id.Map.filter is_new realized.applications in
      t.asked <- Ids.add module_id t.asked;
      t.known <- Realized.union t.known realized;
      index_applications t applications
  | None -> raise (Failed (Not_available module_id))

(* Adds [applications] to those that are found by what they make. *)
and index_applications t applications =
  Instance_id.Map.iter
    (fun instance_id (written : Realized.application) ->
      let { Realized.arguments; argument_of; _ } = written in
      let { type_of; body_of; _ } : Realized.names = arguments in
      add_application t written.application_id { type_of; body_of; argument_of };
      let application =
        { application = written; shown = lazy (shown t written) }
      in
      Symbols.iter
        (fun declared symbol ->
          t.made <- Symbols.add symbol { application; declared } t.made)
        written.made;
      Option.iter
        (fun functor_ ->
          t.in_bodies <-
            Functors.update functor_
              (fun others ->
                Some
                  ({ instance_id; application }
                  :: Option.value others ~default:[]))
              t.in_bodies)
        written.in_body_of)
    applications

and next_of_symbol : type a.
    t -> Symbol.t -> (Realized.t -> a option) -> a option =
 fun t symbol find ->
  next t (Symbol.module_id symbol) (Symbol.owner symbol) find

and next_global t symbol =
  next_of_symbol t symbol (fun { names; _ } ->
      Symbols.find_opt symbol names.global_of)

(* The functions and variables of an application, by what the body of the functor
   calls them. After

     module map(elem : Ord) : { module p : Set; module q : Set; } {
         module keys = sorted(elem);
         module p = keys;
         module q = keys;
     }
     module a = map(int_ord);

   `a::p::insert` and `a::q::insert` are one function, the `keys::insert` of the
   body. It gets the first of the two names. *)
and shown t (application : Realized.application) =
  Symbols.fold
    (fun declared made shown ->
      match global_in_functor t declared with
      | Defined_there defined when not (Symbols.mem defined shown) ->
          Symbols.add defined made shown
      | Defined_there _ | Of_parameter _ | Outside _ -> shown)
    application.made Symbols.empty

(* What [symbol] is, as far as the functor that it is in can say. *)
and global_in_functor t symbol =
  match Symbol.owner symbol with
  | Parameter _ -> Of_parameter symbol
  | File | Module _ | Module_type | Application _ ->
      Outside (Clam_symbol symbol)
  | Functor _ -> (
      match Symbols.find_opt symbol t.made with
      | Some { application; declared } -> made_in_functor t application declared
      | None -> (
          match next_global t symbol with
          | Some global -> real_global_in_functor t global
          | None -> Defined_there symbol))

and real_global_in_functor t : Realized.real_global -> in_functor = function
  | Clam_symbol symbol -> global_in_functor t symbol
  | C_global _ as global -> Outside global

(* What an application in the body of a functor makes for [declared]. That one is
   what the functor which is applied there calls it. *)
and made_in_functor t { application = { arguments; _ }; shown } declared =
  match global_in_functor t declared with
  | Defined_there defined ->
      Defined_there (Symbols.find defined (Lazy.force shown))
  | Outside _ as outside -> outside
  | Of_parameter symbol ->
      global_of_argument t arguments symbol |> real_global_in_functor t

(* What [symbol], a function or a variable of a parameter, is in the [arguments]
   of an application.

   A user of a functor that the `.clmi` declares gives an argument for the
   parameter there, which the definition can call something else. So if the
   application has nothing for a name of a parameter, that leads to another:

     coll.clmi   module cell(elem : Ord) : CellOf;
     coll.clm    module cell(e : Ord) { ... }        e::Key     --->  elem::Key
     main.clm    module a = coll::cell(int_ord);     elem::Key  --->  int

   An application in `coll.clm` has something for `e::Key` itself. The same goes
   for the types, the structs and the modules below. *)
and global_of_argument t (arguments : Realized.names) symbol :
    Realized.real_global =
  match Symbols.find_opt symbol arguments.global_of with
  | Some argument -> argument
  | None -> (
      match next_global t symbol with
      | None -> nothing_for_parameter symbol
      | Some next -> (
          match real_global_in_functor t next with
          | Of_parameter other -> global_of_argument t arguments other
          | Outside global -> global
          | Defined_there _ -> failwith "a parameter that the body makes"))

let next_type t symbol =
  next_of_symbol t symbol (fun { names; _ } ->
      Symbols.find_opt symbol names.type_of)

let next_body t id =
  next t (Body_id.module_id id) (Body_id.owner id) (fun { names; _ } ->
      Body_id.Map.find_opt id names.body_of)

let create known ~implementation ~own =
  let t =
    {
      implementation;
      known;
      asked = Ids.singleton own;
      made = Symbols.empty;
      applications = Applications.empty;
      without_real_arguments = [];
      in_bodies = Functors.empty;
    }
  in
  index_applications t known.applications;
  t

let of_what_was_read t = { t with implementation = Fun.const None }

let application t instance_id =
  Instance_id.Map.find_opt instance_id t.known.applications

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
  | File _ | C_headers _ | Parameter _ -> written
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

let with_real_arguments_of t =
  Symbol.Application.map_arguments (argument_from t ~seen:Instance_id.Set.empty)

(* What [argument], of an application in the body of a functor, is in an
   application of that functor. *)
let rec argument_in t ({ argument_of; _ } as arguments : arguments)
    (argument : Symbol.Application.argument) =
  match argument.identity with
  | File _ | C_headers _ | Module _ -> argument
  | Parameter instance -> (
      match
        ( Instance_id.Map.find_opt instance argument_of,
          Instance_id.Map.find_opt instance t.known.argument_of )
      with
      | Some given, _ -> given
      | None, Some (Some other) -> argument_in t arguments other
      | None, (Some None | None) ->
          failwith "a parameter that the application has nothing for")

(* Adds each application of [without_real_arguments] by its real arguments too. *)
let rec add_with_real_arguments t =
  match t.without_real_arguments with
  | [] -> ()
  | written :: rest ->
      let real = with_real_arguments_of t written in
      let arguments = Applications.find written t.applications in
      t.without_real_arguments <- rest;
      t.applications <- Applications.add real arguments t.applications;
      add_with_real_arguments t

(* What the parameters of the application [id] are, which can have been written
   with other names for its arguments. *)
let rec arguments_of t id =
  match known_arguments_of t id with
  | Some arguments -> arguments
  | None -> (
      add_those_in_bodies t;
      match known_arguments_of t id with
      | Some arguments -> arguments
      | None -> failwith "an application that was not read")

and known_arguments_of t id =
  match Applications.find_opt id t.applications with
  | Some _ as known -> known
  | None ->
      add_with_real_arguments t;
      Applications.find_opt (with_real_arguments_of t id) t.applications

(* The application [inner], from the body of the functor of [outer], as it is in
   [outer]:

     module map(elem : Ord) { module keys = sorted(elem); }

   For `map(int_ord)` and `sorted(elem)` it is `sorted(int_ord)`. The arguments
   only go one step here, as those of an application that is written do. *)
and application_in t ~outer inner =
  let outer_arguments = arguments_of t outer in
  let id =
    Symbol.Application.inside inner ~outer
      ~argument:(argument_in t outer_arguments)
  in
  if not (Applications.mem id t.applications) then
    add_application t id
      (arguments_in t ~outer outer_arguments (arguments_of t inner));
  id

and arguments_in t ~outer outer_arguments
    ({ type_of; body_of; argument_of } : arguments) =
  let mapper = one_step t ~outer outer_arguments in
  {
    type_of = Symbols.map (Core_map.ty mapper) type_of;
    body_of = Body_id.Map.map mapper.body body_of;
    argument_of =
      Instance_id.Map.map (argument_in t outer_arguments) argument_of;
  }

and one_step t ~outer ({ type_of; body_of; _ } as arguments : arguments) :
    Core_map.mapper =
  let abstract symbol =
    match (Symbol.unapply symbol, Symbol.owner symbol) with
    | Some (inner, written), _ ->
        Abstract (Symbol.apply written (application_in t ~outer inner))
    | None, Functor _ -> Abstract (Symbol.apply symbol outer)
    | None, Parameter _ -> (
        match (Symbols.find_opt symbol type_of, next_type t symbol) with
        | Some argument, _ -> argument
        | None, Some ty -> Core_map.ty (one_step t ~outer arguments) ty
        | None, None -> nothing_for_parameter symbol)
    | None, (File | Module _ | Module_type | Application _) -> Abstract symbol
  in
  let rec body id =
    match (Body_id.unapply id, Body_id.owner id) with
    | Some (inner, written), _ ->
        Body_id.apply written (application_in t ~outer inner)
    | None, Functor _ -> Body_id.apply id outer
    | None, Parameter _ -> (
        match (Body_id.Map.find_opt id body_of, next_body t id) with
        | Some argument, _ -> argument
        | None, Some other -> body other
        | None, None -> no_struct_for_parameter ())
    | None, (File | Module _ | Module_type | Application _) -> id
  in
  { abstract; body; global = Fun.id }

(* Adds the applications that those which are known have in them, at any depth.
   `Interface` can give a type of one:

     module a = map(int_ord);        `a::keys::Set` is that of `sorted(int_ord)` *)
and add_those_in_bodies t =
  let rec add ~seen = function
    | [] -> ()
    | (outer : Symbol.Application.t) :: rest ->
        let inside =
          Functors.find_opt outer.functor_ t.in_bodies
          |> Option.value ~default:[]
          |> List.map (fun { application = { application; _ }; _ } ->
              application_in t ~outer application.application_id)
          |> List.filter (fun id -> not (Symbol.Application.Set.mem id seen))
        in
        add
          ~seen:
            (List.fold ~init:seen (Fun.flip Symbol.Application.Set.add) inside)
          (List.rev_append inside rest)
  in
  let known =
    Applications.bindings t.applications |> List.map (fun (id, _) -> id)
  in
  add ~seen:(Symbol.Application.Set.of_list known) known

type global = { global : Core.global; header : C_include.entity option }
type 'global in_application = Made_there of Symbol.t | Is of 'global

(* What [symbol], from the body of the functor, is in an application of it. *)
let in_application t ({ arguments; _ } : Realized.application) symbol =
  match global_in_functor t symbol with
  | Defined_there symbol -> Made_there symbol
  | Outside global -> Is global
  | Of_parameter symbol -> Is (global_of_argument t arguments symbol)

let rec global_from t ~seen symbol =
  let follow = real_global_from t ~seen:(add_symbol symbol seen) in
  let itself = { global = Native symbol; header = None } in
  match Symbols.find_opt symbol t.made with
  | Some { application = { application; shown }; declared } -> (
      match in_application t application declared with
      | Is global -> follow global
      | Made_there defined ->
          let symbol = Symbols.find defined (Lazy.force shown) in
          { global = Native symbol; header = None })
  | None -> next_global t symbol |> Option.fold ~none:itself ~some:follow

and real_global_from t ~seen : Realized.real_global -> global = function
  | Clam_symbol symbol -> global_from t ~seen symbol
  | C_global { global; header } -> { global; header }

let global t = global_from t ~seen:Symbol.Set.empty

let global_in_application t application symbol =
  match in_application t application symbol with
  | Made_there symbol -> Made_there symbol
  | Is global -> Is (real_global_from t ~seen:Symbol.Set.empty global)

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
  | File | Module _ | Module_type -> body_from t ~seen id
  | Application _ ->
      body_from t ~seen
        ((one_step t ~outer:application_id (arguments_of t application_id)).body
           id)
  | Functor _ -> (
      match next_body t id with
      | Some other -> body_in_application t ~seen application_id other
      | None -> Body_id.apply id (with_real_arguments_of t application_id))
  | Parameter _ -> (
      let { body_of; _ } = arguments_of t application_id in
      match (Body_id.Map.find_opt id body_of, next_body t id) with
      | Some argument, _ -> body_from t ~seen argument
      | None, Some other -> body_in_application t ~seen application_id other
      | None, None -> no_struct_for_parameter ())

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
  | File | Module _ | Module_type -> (mapper_from t ~seen).abstract symbol
  | Application _ ->
      (one_step t ~outer:application_id (arguments_of t application_id))
        .abstract symbol
      |> Core_map.ty (mapper_from t ~seen)
  | Functor _ -> (
      match next_type t symbol with
      | Some ty -> Core_map.ty (types_in_application t ~seen application_id) ty
      | None -> failwith "a type of a functor that stands for nothing")
  | Parameter _ -> (
      let { type_of; _ } = arguments_of t application_id in
      match (Symbols.find_opt symbol type_of, next_type t symbol) with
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

(* What the application [inner], from the body of a functor, is in [outer], an
   application of that functor. [name] gives the symbol there of a function or a
   variable that the body has. *)
let inside_application t ~name (outer : Realized.application)
    (inner : Realized.application) : Realized.application =
  let outer_id = outer.application_id in
  let application_id = application_in t ~outer:outer_id inner.application_id in
  let { type_of; body_of; argument_of } = arguments_of t application_id in
  let argument : Realized.real_global -> Realized.real_global = function
    | C_global _ as global -> global
    | Clam_symbol symbol -> (
        match in_application t outer symbol with
        | Is global -> global
        | Made_there _ -> failwith "a module of the body as an argument")
  in
  let made symbol =
    match in_application t outer symbol with
    | Made_there defined -> Some (name defined)
    | Is _ -> None
  in
  {
    application_id;
    owner = Symbol.Owner.in_application inner.owner ~made:outer.owner;
    in_body_of = None;
    arguments =
      {
        type_of;
        body_of;
        global_of = Symbols.map argument inner.arguments.global_of;
      };
    argument_of;
    made = Symbols.filter_map (fun _ -> made) inner.made;
    abstract_types = inner.abstract_types;
  }

(* The applications in the body of [functor_], in order. If its `.clmi` only
   declares it, the `.clm` has them. *)
let applications_in_body t (functor_ : Symbol.Application.functor_) =
  if
    Ids.mem functor_.module_id t.known.declare_functors
    && not (Ids.mem functor_.module_id t.asked)
  then ask t functor_.module_id;
  Functors.find_opt functor_ t.in_bodies
  |> Option.value ~default:[]
  |> List.rev_map (fun { instance_id; application = { application; _ } } ->
      (instance_id, application))

type visited = In_progress | Finished

(* Goes through the functors depth first. [path] is the way to [functor_], the
   last one first. If it has [functor_] in it already, that is a circle:

     f   ---->   two::g   ---->   one::f

   [at] is the last application on the way that [module_id] has itself. *)
let check_functors_end t module_id =
  let is_own id = Module_id.equal module_id id in
  let visited = ref Functors.empty in
  let rec visit ?at path (functor_ : Symbol.Application.functor_) =
    match (Functors.find_opt functor_ !visited, at) with
    | Some Finished, _ -> ()
    | Some In_progress, None -> failwith "a functor that nothing applies"
    | Some In_progress, Some at ->
        let is_other =
          Fun.negate (Symbol.Application.equal_functors functor_)
        in
        let circle =
          (functor_ :: List.take_while is_other path) @ [ functor_ ]
        in
        raise (Failed (Applied_in_own_body { at; circle = List.rev circle }))
    | None, _ ->
        visited := Functors.add functor_ In_progress !visited;
        applications_in_body t functor_
        |> List.iter (follow ?at (functor_ :: path));
        visited := Functors.add functor_ Finished !visited
  and follow ?at path (instance, { Realized.application_id; _ }) =
    let at =
      match at with
      | Some at when not (is_own (Instance_id.module_id instance)) -> at
      | Some _ | None -> instance
    in
    visit ~at path application_id.functor_
  in
  Functors.iter
    (fun functor_ _ -> if is_own functor_.module_id then visit [] functor_)
    t.in_bodies;
  Instance_id.Map.iter
    (fun instance (application : Realized.application) ->
      if is_own (Instance_id.module_id instance) then
        follow [] (instance, application))
    t.known.applications
