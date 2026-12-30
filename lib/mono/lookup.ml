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

(* Raised for an application only while [add_those_in_bodies] looks for more. *)
exception Not_known_yet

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

type made_module = {
  instance_id : Instance_id.t;
  application : Realized.application;
  outer : made_module option;
  name : Symbol.t -> Symbol.t;
}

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
  mutable is_adding : bool;  (** whether [add_those_in_bodies] is running *)
  mutable in_bodies : in_body list Functors.t;
      (** the applications in the body of each functor, also in a functor in
          there, the last one first *)
  mutable by_module : application Instance_id.Map.t;
      (** each application by the module that it makes *)
  mutable made_modules : made_module Instance_id.Map.t;
      (** those that were asked for *)
}

let add_application t application_id arguments =
  t.applications <- Applications.add application_id arguments t.applications;
  t.without_real_arguments <- application_id :: t.without_real_arguments

type in_functor =
  | Defined_there of Symbol.t
  | Of_parameter of Symbol.t
  | Outside of Realized.real_global

(* Whether the functor of [application] defines [symbol], which one around it can
   do too. *)
let is_defined_by ({ application_id; _ } : Realized.application) symbol =
  match Symbol.owner symbol with
  | Functor { functor_; _ } ->
      Symbol.Application.equal_functors functor_ application_id.functor_
  | File | Module _ | Module_type | Parameter _ | Application _ -> false

(* Whether the body of [functor_] has the application, and not that of a functor in
   there. *)
let is_in_body_of functor_ ({ in_body_of; _ } : Realized.application) =
  Option.exists (Symbol.Application.equal_functors functor_) in_body_of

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
      t.by_module <- Instance_id.Map.add instance_id application t.by_module;
      Symbols.iter
        (fun declared symbol ->
          t.made <- Symbols.add symbol { application; declared } t.made)
        written.made;
      Option.fold ~none:[]
        ~some:(fun functor_ ->
          functor_ :: Symbol.Application.functors_around functor_)
        written.in_body_of
      |> List.iter (fun functor_ ->
          t.in_bodies <-
            Functors.update functor_
              (fun others ->
                Some
                  ({ instance_id; application }
                  :: Option.value others ~default:[]))
              t.in_bodies))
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
      | Defined_there defined
        when is_defined_by application defined
             && not (Symbols.mem defined shown) ->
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
      | Some { application; declared } ->
          global_in_functor t declared |> in_application t application
      | None -> (
          match next_global t symbol with
          | Some global -> real_global_in_functor t global
          | None -> Defined_there symbol))

and real_global_in_functor t : Realized.real_global -> in_functor = function
  | Clam_symbol symbol -> global_in_functor t symbol
  | C_global _ as global -> Outside global

(* What a function or a variable, which the functor of [application] calls
   [found], is in what that makes. If a functor around that one has it, the module
   that the functor is in says it:

     module outer(elem : Any) {
         module inner(other : Any) : { int f(); } { using elem::f; }
     }
     module map(e : Any) {
         module k = outer(e);
         module p = k::inner(e);       p::f  ->  elem::f  ->  in k: e::f
     }

   If that functor is not applied, as where the body of `outer` applies `inner`,
   it stays what it is.

   A user of a functor that the `.clmi` declares gives an argument for the
   parameter there, which the definition can call something else. So if no
   application has something for a name of a parameter, that leads to another:

     coll.clmi   module cell(elem : Ord) : CellOf;
     coll.clm    module cell(e : Ord) { ... }        e::Key     --->  elem::Key
     main.clm    module a = coll::cell(int_ord);     elem::Key  --->  int

   An application in `coll.clm` has something for `e::Key` itself. The same goes
   for the types, the structs and the modules below. *)
and in_application t ({ application; shown } as made) found =
  let { Realized.arguments; functor_in; _ } = application in
  let around () =
    Option.fold functor_in ~none:found ~some:(fun module_ ->
        in_module t module_ found)
  in
  match found with
  | Outside _ -> found
  | Defined_there symbol when is_defined_by application symbol ->
      Defined_there (Symbols.find symbol (Lazy.force shown))
  | Defined_there _ -> around ()
  | Of_parameter symbol -> (
      match Symbols.find_opt symbol arguments.global_of with
      | Some argument -> real_global_in_functor t argument
      | None -> (
          match around () with
          | Of_parameter other when Symbol.equal other symbol ->
              next_global t symbol
              |> Option.fold ~none:found ~some:(fun next ->
                  real_global_in_functor t next |> in_application t made)
          | (Of_parameter _ | Defined_there _ | Outside _) as found -> found))

and in_module t instance_id found =
  match Instance_id.application_that_made instance_id with
  | Some { made; in_body } -> in_module t in_body found |> in_module t made
  | None -> in_application t (application_of_module t instance_id) found

and application_of_module t instance_id =
  match Instance_id.Map.find_opt instance_id t.by_module with
  | Some application -> application
  | None -> failwith "a module of an application that was not read"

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
      is_adding = false;
      in_bodies = Functors.empty;
      by_module = Instance_id.Map.empty;
      made_modules = Instance_id.Map.empty;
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
  | None when t.is_adding -> raise Not_known_yet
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

(* What [find] gives for the arguments of the application [id], or for those of one
   around it. If none has something for the parameter, it is what [next] gives: what
   the parameter of a definition in a `.clm` is called in the `.clmi`. A parameter
   of a functor that is not applied stays [parameter], as the `elem` in
   `inner(elem)` below. *)
and given_for : type a.
    t ->
    Symbol.Application.t ->
    parameter:a ->
    next:(unit -> a option) ->
    (arguments -> a option) ->
    a =
 fun t id ~parameter ~next find ->
  let rec search ({ functor_; _ } as id : Symbol.Application.t) =
    match (find (arguments_of t id), functor_.written_in) with
    | (Some _ as argument), _ -> argument
    | None, Application around -> search around
    | None, Body_of _ ->
        next () |> Option.value ~default:parameter |> Option.some
    | None, File_top -> next ()
  in
  match search id with
  | Some argument -> argument
  | None -> failwith "a parameter that has no argument"

and argument_in t ~outer (argument : Symbol.Application.argument) =
  match argument.identity with
  | File _ | C_headers _ | Module _ -> argument
  | Parameter instance ->
      let next () =
        Instance_id.Map.find_opt instance t.known.argument_of
        |> Option.join
        |> Option.map (argument_in t ~outer)
      in
      given_for t outer ~parameter:argument ~next (fun { argument_of; _ } ->
          Instance_id.Map.find_opt instance argument_of)

and type_of_parameter t ~outer symbol =
  let next () =
    next_type t symbol |> Option.map (Core_map.ty (one_step t ~outer))
  in
  given_for t outer ~parameter:(Core.Abstract symbol) ~next
    (fun { type_of; _ } -> Symbols.find_opt symbol type_of)

and body_of_parameter t ~outer id =
  let next () = next_body t id |> Option.map (one_step t ~outer).body in
  given_for t outer ~parameter:id ~next (fun { body_of; _ } ->
      Body_id.Map.find_opt id body_of)

(* The application [inner], from the body of the functor of [outer], as it is in
   [outer]:

     module map(elem : Ord) { module keys = sorted(elem); }

   For `map(int_ord)` and `sorted(elem)` it is `sorted(int_ord)`. The arguments
   only go one step here, as those of an application that is written do.

   [outer] can be in the body of a functor itself, and then so is the result:

     module outer(elem : Ord) {
         module inner(other : Ord) { module keys = sorted(other); }
         module own = inner(elem);
     }

   For `inner(elem)` and `sorted(other)` it is `sorted(elem)`. *)
and application_in t ~outer inner =
  let id =
    Symbol.Application.inside inner ~outer ~argument:(argument_in t ~outer)
  in
  if not (Applications.mem id t.applications) then
    add_application t id (arguments_in t ~outer (arguments_of t inner));
  id

and arguments_in t ~outer ({ type_of; body_of; argument_of } : arguments) =
  let mapper = one_step t ~outer in
  {
    type_of = Symbols.map (Core_map.ty mapper) type_of;
    body_of = Body_id.Map.map mapper.body body_of;
    argument_of = Instance_id.Map.map (argument_in t ~outer) argument_of;
  }

and one_step t ~outer : Core_map.mapper =
  let abstract symbol =
    match (Symbol.unapply symbol, Symbol.owner symbol) with
    | Some (inner, written), _ ->
        Abstract (Symbol.apply written (application_in t ~outer inner))
    | None, Functor _ -> Abstract (Symbol.apply symbol outer)
    | None, Parameter _ -> type_of_parameter t ~outer symbol
    | None, (File | Module _ | Module_type | Application _) -> Abstract symbol
  in
  let body id =
    match (Body_id.unapply id, Body_id.owner id) with
    | Some (inner, written), _ ->
        Body_id.apply written (application_in t ~outer inner)
    | None, Functor _ -> Body_id.apply id outer
    | None, Parameter _ -> body_of_parameter t ~outer id
    | None, (File | Module _ | Module_type | Application _) -> id
  in
  { abstract; body; global = Fun.id }

(* Adds the applications that those which are known have in them, at any depth.
   `Interface` can give a type of one:

     module a = map(int_ord);        `a::keys::Set` is that of `sorted(int_ord)`

   One can need another that is not known yet, as `f(int_ord)::g(elem)` below
   needs `f(int_ord)`:

     module map(elem : Ord) { module k = f(elem); module m = k::g(elem); }

   It then waits until there are more. *)
and add_those_in_bodies t =
  let inside (outer : Symbol.Application.t) =
    Functors.find_opt outer.functor_ t.in_bodies
    |> Option.value ~default:[]
    |> List.filter_map (fun ({ application; _ } : in_body) ->
        let ({ application; _ } : application) = application in
        if is_in_body_of outer.functor_ application then
          Some (outer, application.application_id)
        else None)
  in
  let add_one (outer, inner) =
    match application_in t ~outer inner with
    | id -> Either.Left id
    | exception Not_known_yet -> Right (outer, inner)
  in
  let rec add ~seen applications =
    let before = t.applications in
    let added, waiting = List.partition_map add_one applications in
    if t.applications != before then
      let added =
        Symbol.Application.Set.diff (Symbol.Application.Set.of_list added) seen
      in
      add
        ~seen:(Symbol.Application.Set.union seen added)
        (List.rev_append waiting
           (List.concat_map inside (Symbol.Application.Set.elements added)))
  in
  let known =
    Applications.bindings t.applications |> List.map (fun (id, _) -> id)
  in
  t.is_adding <- true;
  Fun.protect
    ~finally:(fun () -> t.is_adding <- false)
    (fun () ->
      add
        ~seen:(Symbol.Application.Set.of_list known)
        (List.concat_map inside known))

type global = { global : Core.global; header : C_include.entity option }

let rec global_from t ~seen symbol =
  let follow = real_global_from t ~seen:(add_symbol symbol seen) in
  let itself = { global = Native symbol; header = None } in
  match Symbols.find_opt symbol t.made with
  | Some { application; declared } -> (
      match global_in_functor t declared |> in_application t application with
      | Outside global -> follow global
      | Defined_there symbol | Of_parameter symbol ->
          { global = Native symbol; header = None })
  | None -> next_global t symbol |> Option.fold ~none:itself ~some:follow

and real_global_from t ~seen : Realized.real_global -> global = function
  | Clam_symbol symbol -> global_from t ~seen symbol
  | C_global { global; header } -> { global; header }

let global t = global_from t ~seen:Symbol.Set.empty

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
      body_from t ~seen ((one_step t ~outer:application_id).body id)
  | Functor _ -> (
      match next_body t id with
      | Some other -> body_in_application t ~seen application_id other
      | None -> Body_id.apply id (with_real_arguments_of t application_id))
  | Parameter _ ->
      body_of_parameter t ~outer:application_id id |> body_from t ~seen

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
      (one_step t ~outer:application_id).abstract symbol
      |> Core_map.ty (mapper_from t ~seen)
  | Functor _ -> (
      match next_type t symbol with
      | Some ty -> Core_map.ty (types_in_application t ~seen application_id) ty
      | None -> failwith "a type of a functor that stands for nothing")
  | Parameter _ ->
      type_of_parameter t ~outer:application_id symbol
      |> Core_map.ty (mapper_from t ~seen)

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

(* The applications in the body of [functor_] and in the functors in there, in
   order. If its `.clmi` only declares it, the `.clm` has them. *)
let applications_anywhere_in t (functor_ : Symbol.Application.functor_) =
  if
    Ids.mem functor_.module_id t.known.declare_functors
    && not (Ids.mem functor_.module_id t.asked)
  then ask t functor_.module_id;
  Functors.find_opt functor_ t.in_bodies
  |> Option.value ~default:[]
  |> List.rev_map
       (fun ({ instance_id; application = { application; _ } } : in_body) ->
         (instance_id, application))

(* The name in [application] of a function or a variable that the body makes. One
   that the functor does not show, or that has no name in the source, is known by
   its name in the body and the module that is made. *)
let name_in t instance_id (application : Realized.application) =
  let shown = lazy (shown t application) in
  fun symbol ->
    match Symbols.find_opt symbol (Lazy.force shown) with
    | Some made -> made
    | None ->
        let owner : Symbol.Owner.t =
          match Symbol.owner symbol with
          | File -> application.owner
          | (Module _ | Module_type | Parameter _ | Functor _ | Application _)
            as owner ->
              Symbol.Owner.in_application owner ~made:application.owner
        in
        Symbol.instantiate symbol instance_id ~owner

(* [made], or the module around it, that is made by [functor_]. *)
let rec made_by functor_ ({ application; outer; _ } as made) =
  if
    Symbol.Application.equal_functors functor_
      application.application_id.functor_
  then made
  else
    match outer with
    | Some outer -> made_by functor_ outer
    | None -> failwith "a functor that is not around what it has made"

type in_made_module = Named of Symbol.t | Global of Realized.real_global

(* What [symbol], from the body of the functor that makes [made], is there. A
   functor around that one can have it. *)
let rec in_made_module t made symbol =
  let rec argument symbol { application = { arguments; _ }; outer; _ } =
    match (Symbols.find_opt symbol arguments.global_of, outer) with
    | (Some _ as argument), _ -> argument
    | None, Some outer -> argument symbol outer
    | None, None -> None
  in
  match global_in_functor t symbol with
  | Outside global -> Global global
  | Of_parameter symbol -> (
      match argument symbol made with
      | Some argument -> Global argument
      | None -> (
          match next_global t symbol with
          | Some (Clam_symbol other) -> in_made_module t made other
          | Some (C_global _ as global) -> Global global
          | None ->
              Format.kasprintf failwith "the argument has nothing for `%a`"
                Symbol.pp symbol))
  | Defined_there defined -> (
      match Symbol.owner defined with
      | Functor { functor_; _ } ->
          let { name; _ } = made_by functor_ made in
          Named (name defined)
      | File | Module _ | Module_type | Parameter _ | Application _ ->
          failwith "a name that is not from the body of a functor")

let global_in_module t made symbol =
  match in_made_module t made symbol with
  | Named symbol -> { global = Native symbol; header = None }
  | Global global -> real_global_from t ~seen:Symbol.Set.empty global

(* What the application [inner], from the body of a functor, is in [outer], which
   that functor makes. *)
let application_inside t outer (inner : Realized.application) :
    Realized.application =
  let application_id =
    application_in t ~outer:outer.application.application_id
      inner.application_id
  in
  let { type_of; body_of; argument_of } = arguments_of t application_id in
  let argument : Realized.real_global -> Realized.real_global = function
    | C_global _ as global -> global
    | Clam_symbol symbol -> (
        match in_made_module t outer symbol with
        | Global global -> global
        | Named _ -> failwith "a module of the body as an argument")
  in
  let made _ symbol =
    match global_in_functor t symbol with
    | Defined_there defined when is_defined_by outer.application defined ->
        Some (outer.name defined)
    | Defined_there _ | Of_parameter _ | Outside _ -> None
  in
  {
    application_id;
    owner =
      Symbol.Owner.in_application inner.owner ~made:outer.application.owner;
    in_body_of = None;
    functor_in = None;
    arguments =
      {
        type_of;
        body_of;
        global_of = Symbols.map argument inner.arguments.global_of;
      };
    argument_of;
    made = Symbols.filter_map made inner.made;
    abstract_types = inner.abstract_types;
  }

(* The module [instance_id], and each that a functor around it is in. With an
   [inside], it is one that the body of the functor of [inside] can name. *)
let rec made_module ?inside t instance_id =
  match Instance_id.application_that_made instance_id with
  | Some { made; in_body } ->
      module_in_body t (made_module ?inside t made) in_body
  | None -> (
      let ({ application; _ } : application) =
        application_of_module t instance_id
      in
      match (application.in_body_of, inside) with
      | Some functor_, Some inside ->
          module_in_body t (made_by functor_ inside) instance_id
      | None, _ ->
          remembered t instance_id (fun () ->
              let outer = Option.map (made_module t) application.functor_in in
              let name = name_in t instance_id application in
              { instance_id; application; outer; name })
      | Some _, None -> failwith "a module of a functor that is not applied")

(* The module that [in_body], one in the body of the functor of [outer], is in
   there. *)
and module_in_body t outer in_body =
  let instance_id =
    Instance_id.in_application ~made:outer.instance_id in_body
  in
  remembered t instance_id @@ fun () ->
  let ({ application = inner; _ } : application) =
    application_of_module t in_body
  in
  let application = application_inside t outer inner in
  let around =
    match (inner.functor_in, inner.application_id.functor_.written_in) with
    | Some module_, _ -> Some (made_module ~inside:outer t module_)
    | None, Body_of functor_ -> Some (made_by functor_ outer)
    | None, File_top -> None
    | None, Application _ -> failwith "a functor that is in no module"
  in
  let name = name_in t instance_id application in
  { instance_id; application; outer = around; name }

and remembered t instance_id make =
  match Instance_id.Map.find_opt instance_id t.made_modules with
  | Some made -> made
  | None ->
      let made = make () in
      t.made_modules <- Instance_id.Map.add instance_id made t.made_modules;
      made

let modules_in_body t ({ application; _ } as outer) =
  let { functor_; _ } : Symbol.Application.t = application.application_id in
  applications_anywhere_in t functor_
  |> List.filter_map (fun (in_body, application) ->
      if is_in_body_of functor_ application then
        Some (module_in_body t outer in_body)
      else None)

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
        applications_anywhere_in t functor_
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
    (fun functor_ _ ->
      match functor_.written_in with
      | File_top -> if is_own functor_.module_id then visit [] functor_
      | Body_of _ | Application _ -> ())
    t.in_bodies;
  Instance_id.Map.iter
    (fun instance (application : Realized.application) ->
      if is_own (Instance_id.module_id instance) then
        follow [] (instance, application))
    t.known.applications
