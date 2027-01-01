open Core
module Symbols = Symbol.Map
module Body_id = Symbol.Body_id
module Module_id = Symbol.Module_id
module Ids = Module_id.Set
module Instance_id = Symbol.Instance_id

type named_module = { module_id : Module_id.t; path : string list }

type error =
  | Defined_as_itself of { module_ : named_module; through : named_module list }
  | Type_defined_as_itself of { symbol : Symbol.t; through : Symbol.t list }
  | Not_available of Module_id.t
  | Type_not_available of Symbol.t
  | Applied_in_own_body of {
      at : Instance_id.t;
      circle : Symbol.Application.step list;
    }

exception Failed of error

module Functors = Symbol.Application.Functor_map

(* The module [instance_id], as the [argument] of a functor. *)
module Declared_argument = struct
  type t = {
    instance_id : Instance_id.t;
    argument : Symbol.Application.argument;
  }

  let compare a b = Instance_id.compare a.instance_id b.instance_id
end

module Types_followed = Followed.Make (Symbol)
module Globals_followed = Followed.Make (Symbol)
module Bodies_followed = Followed.Make (Body_id)
module Arguments_followed = Followed.Make (Declared_argument)

type made = { by : Instance_id.t; declared : Symbol.t }

type in_body = {
  instance_id : Instance_id.t;
  application : Realized.application;
}

(* A function or a variable, by the module whose functor defines it and its name in
   the body of that. *)
module Definitions = Map.Make (struct
  type t = Instance_id.t * Symbol.t

  let compare (a, a_symbol) (b, b_symbol) =
    match Instance_id.compare a b with
    | 0 -> Symbol.compare a_symbol b_symbol
    | order -> order
end)

(* What is given for a functor of a parameter. It names what [user] does, the module
   that has the application with the argument. That is [None] at the top of a
   file. *)
type given = { functor_ : Realized.given_functor; user : made_module option }

and content =
  | Body  (** what the body of the functor has *)
  | Given of Realized.given_functor
      (** what the one makes that is given for a functor of a parameter *)

and made_module = {
  instance_id : Instance_id.t;
  application_id : Symbol.Application.t;
  written : Realized.application;
  owner : Symbol.Owner.t;
  parent : made_module option;
      (** the module whose functor applies this one's *)
  outer : made_module option;  (** the one that the functor is in *)
  content : content;
  functors : given Functors.t;
  mutable found : found Symbols.t;  (** {!in_made_module} *)
  mutable names : Symbol.t Symbols.t;  (** {!name} *)
  shown : Symbol.t Definitions.t Lazy.t;
      (** what the functor calls each function and variable that it shows *)
}

and found =
  | Defined of { by : made_module; symbol : Symbol.t }
  | Is of Realized.real_global

type hidden_types =
  | Needed
  | Known_if of (Module_id.t -> Realized.t option)
  | Left_abstract

type t = {
  implementation : Module_id.t -> Realized.t option;
  hidden_types : hidden_types;
  in_interfaces : adt Body_id.Map.t;
      (** the structs that were known before anything was asked *)
  mutable known : Realized.t;
  mutable asked : Ids.t;  (** the modules whose implementation is in [known] *)
  mutable made : made Symbols.t;
      (** for a function or a variable of an application, as `a::holds`, what
          the functor calls it *)
  applications : (slot, Realized.application) Nested_applications.t;
  with_real_arguments : Symbol.Application.mapped;
      (** what [with_real_arguments_of] has found. Each use of a type asks. *)
  mutable in_bodies : in_body list Functors.t;
      (** the applications in the body of each functor, also in a functor in
          there, the last one first *)
  mutable by_module : Realized.application Instance_id.Map.t;
      (** each application by the module that it makes *)
  mutable made_modules : made_module Instance_id.Map.t;
      (** those that were asked for *)
}

(* Whether the body of [functor_] has the application, and not that of a functor in
   there. *)
let is_in_body_of functor_ ({ applied_by; _ } : Realized.application) =
  Option.exists
    (fun user ->
      Symbol.Application.functor_of_user user
      |> Symbol.Application.equal_functors functor_)
    applied_by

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
  | None, (In_file _ | Module_type) -> None
  | None, Functor { path = _ :: _; declared = By_body; _ } -> None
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
  | Some realized -> learn t module_id realized
  | None -> raise (Failed (Not_available module_id))

and learn t module_id realized =
  let applications =
    Instance_id.Map.filter
      (fun instance _ ->
        not (Instance_id.Map.mem instance t.known.applications))
      realized.applications
  and functors =
    Functors.filter
      (fun functor_ _ -> not (Functors.mem functor_ t.known.functors))
      realized.functors
  in
  t.asked <- Ids.add module_id t.asked;
  t.known <- Realized.union t.known realized;
  index t ~applications ~functors

(* Adds [applications] and [functors] to what is found by what it makes. *)
and index t ~applications ~functors =
  Instance_id.Map.iter
    (fun instance_id (application : Realized.application) ->
      let in_body_of =
        Option.map Symbol.Application.functor_of_user application.applied_by
      in
      index_application t instance_id application ~in_body_of;
      Option.fold ~none:[]
        ~some:(fun functor_ ->
          functor_ :: Symbol.Application.functors_around functor_)
        in_body_of
      |> List.iter (fun functor_ ->
          t.in_bodies <-
            Functors.update functor_
              (fun others ->
                Some
                  ({ instance_id; application }
                  :: Option.value others ~default:[]))
              t.in_bodies))
    applications;
  Functors.iter (fun _ -> index_given t) functors

and index_application t instance_id written ~in_body_of =
  Nested_applications.add t.applications ~in_body_of written.application_id
    written;
  t.by_module <- Instance_id.Map.add instance_id written t.by_module;
  Symbols.iter
    (fun declared symbol ->
      t.made <- Symbols.add symbol { by = instance_id; declared } t.made)
    written.made;
  Functors.iter (fun _ -> index_given t) written.functors

(* It is in no body: a functor of a parameter has another one in each application
   of the functor around it. *)
and index_given t { Realized.instance_id; application; makes = _ } =
  index_application t instance_id application ~in_body_of:None

let next_of_symbol : type a.
    t -> Symbol.t -> (Realized.t -> a option) -> a option =
 fun t symbol find ->
  next t (Symbol.module_id symbol) (Symbol.owner symbol) find

let next_global t symbol =
  next_of_symbol t symbol (fun { names; _ } ->
      Symbols.find_opt symbol names.global_of)

(* An abstract type of a `.clmi`, as `lib::Total`, stands for nothing before the
   `.clm` is read, which this does. *)
let rec next_type t symbol =
  let module_id = Symbol.module_id symbol in
  let next =
    next_of_symbol t symbol (fun { names; _ } ->
        Symbols.find_opt symbol names.type_of)
  in
  match (next, Symbol.owner symbol, t.hidden_types) with
  | None, In_file _, (Needed | Known_if _) when Ids.mem module_id t.asked ->
      failwith "a declared type that its implementation does not define"
  | None, In_file _, Needed -> (
      match ask t module_id with
      | () -> next_type t symbol
      | exception Failed (Not_available _) ->
          raise (Failed (Type_not_available symbol)))
  | None, In_file _, Known_if implementation ->
      let realized = implementation module_id in
      Option.iter (learn t module_id) realized;
      if Option.is_some realized then next_type t symbol else None
  | (Some _ | None), _, _ -> next

let next_body t id =
  next t (Body_id.module_id id) (Body_id.owner id) (fun { names; _ } ->
      Body_id.Map.find_opt id names.body_of)

(* For the definition of a functor that the interface declares, a functor of its
   parameter is that of the parameter there. *)
let next_functor t (functor_ : Symbol.Application.functor_) =
  next t functor_.module_id (Symbol.Owner.parameters_of functor_)
    (fun { functors; _ } -> Functors.find_opt functor_ functors)

let create (known : Realized.t) ~hidden_types ~implementation ~own =
  let t =
    {
      implementation;
      hidden_types;
      in_interfaces = known.adts;
      known;
      asked = Ids.singleton own;
      made = Symbols.empty;
      applications = Nested_applications.create ();
      with_real_arguments = Symbol.Application.nothing_mapped ();
      in_bodies = Functors.empty;
      by_module = Instance_id.Map.empty;
      made_modules = Instance_id.Map.empty;
    }
  in
  index t ~applications:known.applications ~functors:known.functors;
  t

let of_what_was_read t =
  { t with implementation = Fun.const None; hidden_types = Left_abstract }

let application t instance_id =
  Instance_id.Map.find_opt instance_id t.known.applications

(* [found] is what [Followed] says of a name in the module [module_of name]. That
   one is defined as itself if the name was followed before. *)
let or_defined_as_itself module_of name found =
  match found with
  | Ok followed -> followed
  | Error through ->
      raise
        (Failed
           (Defined_as_itself
              { module_ = module_of name; through = List.map module_of through }))

let named_argument ({ instance_id; argument } : Declared_argument.t) =
  {
    module_id = Instance_id.module_id instance_id;
    path =
      List.map
        (Symbol.Application.segment_text ~file_name:Symbol.Named_file.name)
        argument.inside;
  }

let add_argument argument seen =
  Arguments_followed.add seen argument
  |> or_defined_as_itself named_argument argument

let rec argument_from t ~seen (written : Symbol.Application.argument) =
  match written.identity with
  | File _ | C_headers _ | Parameter _ -> written
  | Module { written_in = Body_of _; _ } -> written
  | Made_by _ | Module { written_in = Application _; _ } ->
      Symbol.Application.map_argument ~functor_:(Fun.const None)
        (argument_from t ~seen) written
  | Module { instance; written_in = File_top } -> (
      let module_id = Instance_id.module_id instance in
      match Instance_id.Map.find_opt instance t.known.argument_of with
      | None -> written
      | Some (Some real) ->
          let followed : Declared_argument.t =
            { instance_id = instance; argument = written }
          in
          argument_from t ~seen:(add_argument followed seen) real
      | Some None when Ids.mem module_id t.asked ->
          failwith "a declared module that its implementation does not define"
      | Some None ->
          ask t module_id;
          argument_from t ~seen written)

let with_real_arguments_of t =
  Symbol.Application.map_arguments ~mapped:t.with_real_arguments
    ~functor_:(Fun.const None)
    (argument_from t ~seen:Arguments_followed.none)

(* What the applications are made of here. The parameter of a definition in a
   `.clm` is known as that of the `.clmi`:

     coll.clmi   module cell(elem : Ord) : CellOf;
     coll.clm    module cell(e : Ord) { ... }        e::Key     --->  elem::Key
     main.clm    module a = coll::cell(int_ord);     elem::Key  --->  int

   An application in `coll.clm` has something for `e::Key` itself. *)
let given_functor ({ makes; application; _ } : Realized.given_functor) :
    slot Nested_applications.given_functor =
  {
    applied = application.application_id;
    type_made = Fun.flip Symbols.find_opt makes.type_of;
    body_made = Fun.flip Body_id.Map.find_opt makes.body_of;
  }

let language t : (slot, Realized.application) Nested_applications.language =
  {
    arguments =
      (fun { arguments = { type_of; body_of; _ }; argument_of; functors; _ } ->
        {
          type_of = Fun.flip Symbols.find_opt type_of;
          body_of = Fun.flip Body_id.Map.find_opt body_of;
          argument_of = Fun.flip Instance_id.Map.find_opt argument_of;
          functor_of =
            (fun functor_ ->
              Functors.find_opt functor_ functors |> Option.map given_functor);
        });
    opaque = (fun symbol -> Core_type.unqualified (Abstract symbol));
    substitute =
      (fun { abstract; body } ->
        Core_map.slot { abstract; body; global = Fun.id; constant = Fun.id });
    real_argument = argument_from t ~seen:Arguments_followed.none;
    other_names =
      {
        type_of = next_type t;
        body_of = next_body t;
        argument_of =
          (fun instance ->
            Instance_id.Map.find_opt instance t.known.argument_of |> Option.join);
        functor_of =
          (fun functor_ -> next_functor t functor_ |> Option.map given_functor);
      };
    no_argument = (fun ~what -> failwith what);
  }

let step_inside t outer =
  Nested_applications.inside (language t) t.applications ~outer

type global = { global : Core.global; header : C_include.entity option }

(* [made], or the module around it, that is made by [functor_]. *)
let rec made_by functor_ ({ written; outer; _ } as made) =
  if Symbol.Application.equal_functors functor_ written.application_id.functor_
  then made
  else
    match outer with
    | Some outer -> made_by functor_ outer
    | None -> failwith "a functor that is not around what it has made"

(* What [find] has in [made], or else in a module around it. *)
let rec in_or_around find ({ outer; _ } as made) =
  match find made with
  | Some _ as found -> found
  | None -> Option.and_then (in_or_around find) outer

(* What is given in [made] for a functor of a parameter. *)
let functor_given t made functor_ =
  match
    in_or_around
      (fun { functors; _ } -> Functors.find_opt functor_ functors)
      made
  with
  | Some given -> given
  | None -> (
      match next_functor t functor_ with
      | Some functor_ -> { functor_; user = Some made }
      | None -> failwith "a functor of a parameter that has no argument")

let application_of_module t instance_id =
  match Instance_id.Map.find_opt instance_id t.by_module with
  | Some application -> application
  | None -> failwith "a module of an application that was not read"

(* What [symbol] is in [made], where the body of the functor names it. In

     module use(c : Collections) {
         module ints = c::sorted(int_ord);
         module keys = holding(int_ord);
         int count = 0;
     }
     module u = use(coll);

   `count` is defined by `u` itself, and `keys::add` by `u::keys`, the module that
   `holding` makes there. For `ints::compare`, `coll::sorted` says what it is: that
   can be its parameter's `elem::compare`, which is then `int_ord::compare`. *)
let rec in_made_module t made symbol =
  match Symbols.find_opt symbol made.found with
  | Some found -> found
  | None ->
      let found = find_in_made_module t made symbol in
      made.found <- Symbols.add symbol found made.found;
      found

and find_in_made_module t made symbol =
  match (Symbol.owner symbol, Symbols.find_opt symbol t.made) with
  | (In_file _ | Module _ | Module_type | Application _), _ ->
      Is (Clam_symbol symbol)
  | Parameter _, _ -> (
      match in_or_around (fun made -> argument t made symbol) made with
      | Some argument -> argument
      | None -> (
          match next_global t symbol with
          | Some next -> real_global_in_made_module t made next
          | None ->
              Format.kasprintf failwith "the argument has nothing for `%a`"
                Symbol.pp symbol))
  | Functor _, Some { by; declared } ->
      in_made_module t (made_module ~inside:made t by) declared
  | Functor { functor_; _ }, None -> (
      let by = made_by functor_ made in
      match by.content with
      | Given { makes; _ } -> (
          match Symbols.find_opt symbol makes.global_of with
          | Some global -> real_global_in_made_module t by global
          | None ->
              Format.kasprintf failwith "the given functor has no `%a`"
                Symbol.pp symbol)
      | Body -> (
          match next_global t symbol with
          | Some next -> real_global_in_made_module t made next
          | None -> Defined { by; symbol }))

and real_global_in_made_module t made : Realized.real_global -> found = function
  | Clam_symbol symbol -> in_made_module t made symbol
  | C_global _ as global -> Is global

(* What the argument has for [symbol], a name of a parameter of the functor that
   makes the module. *)
and argument t { written; parent; _ } symbol =
  Symbols.find_opt symbol written.arguments.global_of
  |> Option.map (fun global ->
      Option.fold parent ~none:(Is global) ~some:(fun parent ->
          real_global_in_made_module t parent global))

(* The module [instance_id], and each that a functor around it is in. With an
   [inside], it is one that the body of the functor of [inside] can name. *)
and made_module ?inside t instance_id =
  match Instance_id.application_that_made instance_id with
  | Some { made; in_body } ->
      module_in_body t (made_module ?inside t made) in_body
  | None -> (
      match ((application_of_module t instance_id).applied_by, inside) with
      | Some user, Some inside ->
          let functor_ = Symbol.Application.functor_of_user user in
          module_in_body t (made_by functor_ inside) instance_id
      | None, _ -> made_from t instance_id instance_id ~parent:None
      | Some _, None -> failwith "a module of a functor that is not applied")

(* The module that [in_body], one in the body of the functor of [parent], is in
   there. *)
and module_in_body t parent in_body =
  made_from t in_body ~parent:(Some parent)
    (Instance_id.in_application ~made:parent.instance_id in_body)

(* The module [instance_id], for the application that makes [in_body]. *)
and made_from t in_body instance_id ~parent =
  match Instance_id.Map.find_opt instance_id t.made_modules with
  | Some made -> made
  | None ->
      let made =
        make_module t instance_id (application_of_module t in_body) ~parent
      in
      t.made_modules <- Instance_id.Map.add instance_id made t.made_modules;
      made

(* The module that [functor_] makes for [made], which is [made] itself or one that
   is given for it. In

     module use(m : Makes) { module a = m::outer(int_ord); }
     module u = use(coll);

   it is `coll::outer(int_ord)` for `u::a`, if [functor_] is `coll::outer`. That has
   the functor `inner` of an `u::a::inner`. *)
and with_code_of t functor_ made =
  match made.content with
  | Given { instance_id; _ }
    when not
           (Symbol.Application.equal_functors functor_
              made.written.application_id.functor_) ->
      module_in_body t made instance_id |> with_code_of t functor_
  | Given _ | Body -> made

and make_module t instance_id written ~parent =
  let ({ functor_; _ } as id : Symbol.Application.t) = written.application_id in
  let given =
    match parent with
    | Some parent when Symbol.Application.is_of_parameter functor_ ->
        Some (functor_given t parent functor_)
    | Some _ | None -> None
  in
  let application_id =
    match parent with
    | None -> id
    (* `coll::sorted(elem)` in what is given for `c::sorted(int_ord)`, which was
       found to be `coll::sorted(int_ord)` already. *)
    | Some { content = Given _; application_id; _ } -> application_id
    | Some { content = Body; application_id = outer; _ } ->
        Nested_applications.application_inside (language t) t.applications
          ~outer id
  in
  let outer =
    match (written.functor_in, functor_.written_in, given, parent) with
    | Some module_, Application { functor_ = around; _ }, _, _ ->
        Some (made_module ?inside:parent t module_ |> with_code_of t around)
    | Some _, (File_top | Body_of _), _, _ ->
        failwith "a functor in a module that no application makes"
    | None, _, Some { user; _ }, _ -> user
    | None, Body_of around, None, Some parent -> Some (made_by around parent)
    | None, File_top, None, _ -> None
    | None, Body_of _, None, None | None, Application _, None, _ ->
        failwith "a functor that is in no module"
  in
  let rec made =
    {
      instance_id;
      application_id;
      written;
      owner =
        Option.fold parent ~none:written.owner ~some:(fun { owner; _ } ->
            Symbol.Owner.in_application written.owner ~made:owner);
      parent;
      outer;
      content =
        Option.fold given ~none:Body ~some:(fun { functor_; _ } ->
            Given functor_);
      functors =
        Functors.map
          (fun functor_ -> { functor_; user = parent })
          written.functors;
      found = Symbols.empty;
      names = Symbols.empty;
      shown = lazy (shown_by t made);
    }
  in
  made

(* After

     module map(elem : Ord) : { module p : Set; module q : Set; } {
         module keys = sorted(elem);
         module p = keys;
         module q = keys;
     }
     module a = map(int_ord);

   `a::p::insert` and `a::q::insert` are one function, which `a::keys` defines. It
   is known by the first of the two names. *)
and shown_by t ({ written; _ } as made) =
  Symbols.fold
    (fun declared _ shown ->
      match in_made_module t made declared with
      | Defined { by; symbol } ->
          Definitions.update (by.instance_id, symbol)
            (function Some _ as first -> first | None -> Some declared)
            shown
      | Is _ -> shown)
    written.made Definitions.empty

(* The symbol in [made] for [symbol], which the body has and the functor does not
   show. *)
let hidden_name { instance_id; owner = made; _ } symbol =
  let owner : Symbol.Owner.t =
    match Symbol.owner symbol with
    | In_file _ -> made
    | (Module _ | Module_type | Parameter _ | Functor _ | Application _) as
      owner ->
        Symbol.Owner.in_application owner ~made
  in
  Symbol.instantiate symbol instance_id ~owner

(* The symbol of [definition], a function or a variable that the functor of [made]
   calls [symbol] and defines or has from an application. The module that has the
   application of that functor can show it to others in turn, by another name. *)
let rec name_of definition ({ written; parent; shown; _ } as made) symbol =
  match (Definitions.find_opt definition (Lazy.force shown), parent) with
  | None, _ -> hidden_name made symbol
  | Some declared, None -> Symbols.find declared written.made
  | Some declared, Some parent ->
      name_of definition parent (Symbols.find declared written.made)

let name ({ instance_id; names; _ } as made) symbol =
  match Symbols.find_opt symbol names with
  | Some name -> name
  | None ->
      let name = name_of (instance_id, symbol) made symbol in
      made.names <- Symbols.add symbol name names;
      name

(* The functions below follow a name to its end. [seen] are the names that led
   to this one, and to come to one of them again is an error:

     a::s   ---->   b::t   ---->   a::s *)
let add_symbol symbol seen =
  Globals_followed.add seen symbol
  |> or_defined_as_itself
       (fun symbol ->
         {
           module_id = Symbol.module_id symbol;
           path = Symbol.Owner.path (Symbol.owner symbol);
         })
       symbol

let add_type followed symbol =
  match Types_followed.add followed symbol with
  | Ok followed -> followed
  | Error through -> raise (Failed (Type_defined_as_itself { symbol; through }))

let add_body id seen =
  Bodies_followed.add seen id
  |> or_defined_as_itself
       (fun id ->
         {
           module_id = Body_id.module_id id;
           path = Symbol.Owner.path (Body_id.owner id);
         })
       id

let is_at_top t instance_id =
  Option.is_none (application_of_module t instance_id).applied_by

let rec global_from t ~seen symbol =
  let follow = real_global_from t ~seen:(add_symbol symbol seen) in
  let itself = { global = Native symbol; header = None } in
  match Symbols.find_opt symbol t.made with
  | Some { by; declared } when is_at_top t by -> (
      match in_made_module t (made_module t by) declared with
      | Is global -> follow global
      | Defined { by; symbol } ->
          { global = Native (name by symbol); header = None })
  | Some _ -> itself
  | None -> next_global t symbol |> Option.fold ~none:itself ~some:follow

and real_global_from t ~seen : Realized.real_global -> global = function
  | Clam_symbol symbol -> global_from t ~seen symbol
  | C_global { global; header } -> { global; header }

let global t = global_from t ~seen:Globals_followed.none

let global_in_module t made symbol =
  match in_made_module t made symbol with
  | Defined { by; symbol } ->
      { global = Native (name by symbol); header = None }
  | Is global -> real_global_from t ~seen:Globals_followed.none global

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
  | In_file _ | Module _ | Module_type -> body_from t ~seen id
  | Application _ | Parameter _ ->
      body_from t ~seen ((step_inside t application_id).body id)
  | Functor { functor_; _ } when Symbol.Application.is_of_parameter functor_ ->
      Body_id.apply id (with_real_arguments_of t application_id)
  | Functor _ -> (
      match next_body t id with
      | Some other -> body_in_application t ~seen application_id other
      | None -> Body_id.apply id (with_real_arguments_of t application_id))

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
  let followed = add_type seen in
  let abstract symbol =
    match Symbol.unapply symbol with
    | Some (application_id, written) ->
        type_in_application t ~seen:(followed symbol) application_id written
    | None -> (
        match next_type t symbol with
        | Some held ->
            Core_map.slot (mapper_from t ~seen:(followed symbol)) held
        | None -> Core_type.unqualified (Abstract symbol))
  in
  {
    abstract;
    body = body_from t ~seen:Bodies_followed.none;
    global = mapped_global (global t);
    constant = Fun.id;
  }

(* What the type [symbol], which the functor of [application_id] has, is in that
   application. *)
and type_in_application t ~seen application_id symbol =
  match Symbol.owner symbol with
  | In_file _ | Module _ | Module_type -> (mapper_from t ~seen).abstract symbol
  | Application _ | Parameter _ ->
      (step_inside t application_id).abstract symbol
      |> Core_map.slot (mapper_from t ~seen)
  | Functor { functor_; _ } when Symbol.Application.is_of_parameter functor_ ->
      Core_type.unqualified
        (Abstract
           (Symbol.apply symbol (with_real_arguments_of t application_id)))
  | Functor _ -> (
      match next_type t symbol with
      | Some held ->
          Core_map.slot (types_in_application t ~seen application_id) held
      | None -> failwith "a type of a functor that stands for nothing")

and types_in_application t ~seen application_id : Core_map.mapper =
  {
    abstract = type_in_application t ~seen application_id;
    body = body_in_application t ~seen:Bodies_followed.none application_id;
    global = Fun.id;
    constant = Fun.id;
  }

let mapper t = mapper_from t ~seen:Types_followed.none

let mapper_of_application t application_id ~global =
  {
    (types_in_application t ~seen:Types_followed.none application_id) with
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
      types_in_application t ~seen:Types_followed.none application_id
      |> members written
      |> Option.map (fun (adt : adt) -> { adt with id })

(* The struct as it was written, and not what it is in an application. *)
let written_id id =
  match Body_id.unapply id with Some (_, written) -> written | None -> id

let adt_declaration t id =
  Body_id.Map.find_opt (written_id id) t.known.adts
  |> Option.map (fun adt : declaration ->
      { (Core_type.declaration_of adt) with id })

let structs ?(own = Fun.const None) t : Aggregates.definitions =
  let or_else other found =
    match found with Some _ -> found | None -> other ()
  in
  {
    find = (fun id -> own id |> or_else (fun () -> adt t id));
    declaration =
      (fun id ->
        own id
        |> Option.map Core_type.declaration_of
        |> or_else (fun () -> adt_declaration t id));
    is_whole_behind_pointers =
      (fun id ->
        Option.is_some (own id)
        || Body_id.Map.mem (written_id id) t.in_interfaces);
  }

(* The types come last. In a circle of modules, all that is in them goes round,
   and the error then names the module if it has more than types.

   A `type Handle = lib::Total*;` that nothing uses is no reason to read `lib.clm`,
   so what is hidden there is left as it is. *)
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
  let { abstract; _ } : Core_map.mapper =
    mapper { t with hidden_types = Left_abstract }
  in
  Symbols.iter
    (fun symbol _ -> if is_own symbol then ignore (abstract symbol))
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
  |> List.rev_map (fun ({ instance_id; application } : in_body) ->
      (instance_id, application))

let application_id { application_id; _ } = application_id
let applied_by { written = { applied_by; _ }; _ } = applied_by
let abstract_types { written = { abstract_types; _ }; _ } = abstract_types

let is_of_given_functor { content; _ } =
  match content with Given _ -> true | Body -> false

let modules_in_body t ({ written; content; _ } as made) =
  match content with
  | Given { instance_id; _ } -> [ module_in_body t made instance_id ]
  | Body ->
      let functor_ = written.application_id.functor_ in
      applications_anywhere_in t functor_
      |> List.filter_map (fun (in_body, application) ->
          if is_in_body_of functor_ application then
            Some (module_in_body t made in_body)
          else None)

let is_definition_of functor_ ({ applied_by; _ } : Realized.application) =
  match applied_by with
  | Some (Definition_of defined) ->
      Symbol.Application.equal_functors functor_ defined
  | Some (Body_of _) | None -> false

let has_body t { written; content; _ } =
  let functor_ = written.application_id.functor_ in
  match content with
  | Given _ -> false
  | Body ->
      not
        (applications_anywhere_in t functor_
        |> List.exists (fun (_, application) ->
            is_definition_of functor_ application))

type visited = In_progress | Finished

type next_functor = {
  functor_ : Symbol.Application.functor_;
  given_to : Symbol.Application.functor_ option;
}

(* The functors that an application leads to: the one that is applied, and those
   in its arguments that a parameter asks for, as the body of the first can apply
   them. One of a parameter leads to nothing. It is another functor only once the
   functor around it is applied, and whoever does that leads to that one. *)
let next_functors ({ application_id; functors; _ } : Realized.application) =
  let applied = application_id.functor_ in
  let given (_, ({ application; _ } : Realized.given_functor)) =
    { functor_ = application.application_id.functor_; given_to = Some applied }
  in
  { functor_ = applied; given_to = None }
  :: List.map given (Functors.bindings functors)
  |> List.filter (fun { functor_; _ } ->
      not (Symbol.Application.is_of_parameter functor_))

(* Goes through the functors depth first. [path] is the steps to [functor_], the
   last one first. If one of them starts at [functor_], that is a circle:

     f   ---->   two::g   ---->   one::f

   [at] is the last application on the way that [module_id] has itself. *)
let check_functors_end t module_id =
  let is_own id = Module_id.equal module_id id in
  let visited = ref Functors.empty in
  let functor_of = Symbol.Application.functor_of_user in
  let rec visit ?at path (functor_ : Symbol.Application.functor_) =
    match (Functors.find_opt functor_ !visited, at) with
    | Some Finished, _ -> ()
    | Some In_progress, None -> failwith "a functor that nothing applies"
    | Some In_progress, Some at ->
        let rec back_to_functor = function
          | [] -> failwith "a functor in progress that is not on the way"
          | ({ user; _ } as step : Symbol.Application.step) :: before ->
              if Symbol.Application.equal_functors functor_ (functor_of user)
              then [ step ]
              else step :: back_to_functor before
        in
        let circle = List.rev (back_to_functor path) in
        raise (Failed (Applied_in_own_body { at; circle }))
    | None, _ ->
        visited := Functors.add functor_ In_progress !visited;
        applications_anywhere_in t functor_
        |> List.iter (fun ((_, application) as inner) ->
            let user : Symbol.Application.user =
              if is_definition_of functor_ application then
                Definition_of functor_
              else Body_of functor_
            in
            follow ?at ~from:(user, path) inner);
        visited := Functors.add functor_ Finished !visited
  and follow ?at ?from (instance, application) =
    let at =
      match at with
      | Some at when not (is_own (Instance_id.module_id instance)) -> at
      | Some _ | None -> instance
    in
    next_functors application
    |> List.iter (fun { functor_; given_to } ->
        let path =
          match from with
          | Some (user, before) ->
              { Symbol.Application.user; leads_to = functor_; given_to }
              :: before
          | None -> []
        in
        visit ~at path functor_)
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
        follow (instance, application))
    t.known.applications
