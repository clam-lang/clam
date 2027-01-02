module Body_id = Symbol.Body_id
module Functor_map = Symbol.Application.Functor_map

type defined = {
  functor_id : Symbol.Application.functor_;
  definition : Modules.functor_definition;
  given_functors : Modules.defined_by_another list;
}

type arguments =
  | Of_another_file of Interface_intf.Types.application
  | Of_this_file of {
      pairs : Modules.paired list;
      argument_of : Symbol.Application.argument Symbol.Instance_id.Map.t;
      functors : Modules.defined_by_another list;
    }

type application = {
  application_id : Symbol.Application.t;
  in_body_of : Symbol.Application.functor_ option;
  arguments : arguments;
}

type in_file = {
  type_of : Symbol.t -> Ty.slot;
  body_of_argument : Modules.paired list -> Body_id.t -> Body_id.t option;
  instantiate :
    Body_id.t ->
    of_:Body_id.t ->
    used_at:Source.Span.t ->
    Ty.substitution ->
    unit;
  real : Ty.substitution;
}

type t = {
  loaded : Modules.Loaded.t;
  shown : Counterparts.t;
      (** what each name that the `.clmi` declares is in the definition *)
  defined_at : Source.Span.t Functor_map.t;
  first : Source.Span.t option;
      (** where the first of them is defined, for what is made because of them
      *)
  parameters : Modules.paired list;
      (** those of the definitions with those of the `.clmi` *)
  arguments_of_parameters :
    Symbol.Application.argument Symbol.Instance_id.Map.t;
  names_of_parameters : Symbol.t Symbol.Map.t;  (** the types in them *)
  functors_of_parameters : Modules.defined_by_another list;
  applications : (Ty.slot, arguments) Nested_applications.t Lazy.t;
      (** read once a type needs one, as there can be thousands *)
  real_argument : Symbol.Application.argument -> Symbol.Application.argument;
  real_application : Symbol.Application.t -> Symbol.Application.t;
}

let pairs_of_argument ~loaded ({ parameter; given; _ } : Modules.argument) =
  Modules.pair_with ~loaded parameter (Modules.Loaded.at given loaded)

let types_in ({ declared; other; _ } : Modules.paired) =
  Modules.entities declared
  |> List.filter_map (fun ({ symbol; kind; _ } : Modules.entity) ->
      match kind with
      | Type ->
          Modules.symbol_in other symbol
          |> Option.map (fun given -> (symbol, given))
      | Function | Variable | Constant -> None)

let here ~loaded ({ arguments; _ } as application : Modules.application) =
  Of_this_file
    {
      pairs = List.concat_map (pairs_of_argument ~loaded) arguments;
      argument_of = Modules.arguments_of_parameters ~loaded arguments;
      functors = Modules.given_functors application;
    }

(* Adds the application of each functor that is given for one of a parameter, and of
   those that are given in it. They are in the body of no functor. *)
let rec add_given ~loaded known ~real_application = function
  | Of_another_file { functors; _ } ->
      Functor_map.iter
        (fun _ ({ application; _ } : Interface_intf.Types.given_functor) ->
          add_application ~loaded known ~real_application ~in_body_of:None
            application.application_id (Of_another_file application))
        functors
  | Of_this_file { functors; _ } ->
      add_given_here ~loaded known ~real_application functors

and add_given_here ~loaded known ~real_application =
  List.iter (fun ({ application; _ } : Modules.defined_by_another) ->
      add_application ~loaded known ~real_application ~in_body_of:None
        application.application_id (here ~loaded application))

and add_application ~loaded known ~real_application ~in_body_of id arguments =
  Nested_applications.add known ~in_body_of (real_application id) arguments;
  add_given ~loaded known ~real_application arguments

let create ~loaded functors ~types ~applications ~real_argument
    ~real_application =
  let shown { definition = { declared; shown; _ }; _ } =
    Modules.pair_with ~loaded declared shown
  in
  let parameters =
    List.concat_map
      (fun { definition; _ } ->
        List.concat_map (pairs_of_argument ~loaded) definition.arguments)
      functors
  in
  let functors_of_parameters =
    List.concat_map (fun { given_functors; _ } -> given_functors) functors
  in
  let known (lazy applications) =
    let known = Nested_applications.create () in
    List.iter
      (fun { application_id; in_body_of; arguments } ->
        add_application ~loaded known ~real_application ~in_body_of
          application_id arguments)
      applications;
    add_given_here ~loaded known ~real_application functors_of_parameters;
    known
  in
  {
    loaded;
    shown = Counterparts.create (List.concat_map shown functors) ~types;
    first =
      List.find_map (fun { definition = { at; _ }; _ } -> Some at) functors;
    defined_at =
      List.map
        (fun { functor_id; definition = { at; _ }; _ } -> (functor_id, at))
        functors
      |> List.to_seq |> Functor_map.of_seq;
    parameters;
    arguments_of_parameters =
      List.concat_map (fun { definition; _ } -> definition.arguments) functors
      |> Modules.arguments_of_parameters ~loaded;
    names_of_parameters =
      List.concat_map types_in parameters |> Symbol.Map.of_list;
    functors_of_parameters;
    applications = lazy (known applications);
    real_argument;
    real_application;
  }

let opaque symbol = Ty.mutable_ (Abstract symbol)

let given_in_another_file t
    ({ makes; application } : Interface_intf.Types.given_functor) :
    Ty.slot Nested_applications.given_functor =
  {
    applied = t.real_application application.application_id;
    type_made = Fun.flip Symbol.Map.find_opt makes.type_of;
    body_made = Fun.flip Body_id.Map.find_opt makes.body_of;
  }

let given_here t { type_of; body_of_argument; _ } functors functor_ =
  functors
  |> List.find_opt (fun ({ functor_id; _ } : Modules.defined_by_another) ->
      Symbol.Application.equal_functors functor_id functor_)
  |> Option.map
       (fun
         ({ application; definition = { declared; shown; _ }; _ } :
           Modules.defined_by_another)
         :
         Ty.slot Nested_applications.given_functor
       ->
         let pairs = Modules.pair_with ~loaded:t.loaded declared shown in
         {
           applied = t.real_application application.application_id;
           type_made =
             (fun symbol ->
               Modules.counterpart pairs symbol |> Option.map type_of);
           body_made = body_of_argument pairs;
         })

(* A type of a parameter is what the application has for it. In another file, that
   is the one of the `.clmi`, as only that was known there:

     e::Key   --->   elem::Key   --->   int

   After a mistake there can be no argument, and the type stays what it is. *)
let language t ({ type_of; body_of_argument; _ } as in_file) :
    (Ty.slot, arguments) Nested_applications.language =
  {
    arguments =
      (function
      | Of_another_file
          { arguments = { type_of; body_of; _ }; argument_of; functors; _ } ->
          {
            type_of = Fun.flip Symbol.Map.find_opt type_of;
            body_of = Fun.flip Body_id.Map.find_opt body_of;
            argument_of = Fun.flip Symbol.Instance_id.Map.find_opt argument_of;
            functor_of =
              (fun functor_ ->
                Functor_map.find_opt functor_ functors
                |> Option.map (given_in_another_file t));
          }
      | Of_this_file { pairs; argument_of; functors } ->
          {
            type_of =
              (fun symbol ->
                Modules.counterpart pairs symbol |> Option.map type_of);
            body_of = body_of_argument pairs;
            argument_of = Fun.flip Symbol.Instance_id.Map.find_opt argument_of;
            functor_of = given_here t in_file functors;
          });
    opaque;
    substitute =
      (fun { abstract; body } ->
        Ty.substitute { whole = Ty.by_parts; abstract; body });
    real_argument = t.real_argument;
    other_names =
      {
        type_of =
          (fun symbol ->
            Symbol.Map.find_opt symbol t.names_of_parameters
            |> Option.map type_of);
        body_of = body_of_argument t.parameters;
        argument_of =
          Fun.flip Symbol.Instance_id.Map.find_opt t.arguments_of_parameters;
        functor_of = given_here t in_file t.functors_of_parameters;
      };
    no_argument = (fun ~what:_ -> ());
  }

(* The step gives a type as the file that has the application knows it, so what
   this file knows is put in. A type of the functor itself has no definition if it
   is still abstract here. *)
let in_application t ({ real; _ } as in_file) outer : Ty.substitution =
  let step =
    Nested_applications.inside (language t in_file)
      (Lazy.force t.applications)
      ~outer
  in
  let abstract symbol =
    match Symbol.owner symbol with
    | Functor _ -> step.abstract symbol
    | Parameter _ | Application _ -> step.abstract symbol |> Ty.substitute real
    | In_file _ | Module _ | Module_type -> opaque symbol
  in
  let body id =
    match Body_id.owner id with
    | Functor _ | Parameter _ | Application _ -> step.body id |> real.body
    | In_file _ | Module _ | Module_type -> id
  in
  { whole = Ty.by_parts; abstract; body }

let makes_any t = not (Functor_map.is_empty t.defined_at)

let definition_of t symbol =
  Symbol.application symbol
  |> Option.and_then (fun ({ functor_; _ } : Symbol.Application.t) ->
      Functor_map.find_opt functor_ t.defined_at)

let is_defined t ({ functor_; _ } : Symbol.Application.t) =
  Functor_map.mem functor_ t.defined_at

(* What the body calls [written], a name of the functor of [application_id]. Only
   for a functor that this file defines is it another one. *)
let in_body t application_id counterpart written =
  if is_defined t application_id then
    counterpart t.shown written |> Option.value ~default:written
  else written

let type_of t in_file symbol =
  match Symbol.unapply symbol with
  | Some (application_id, written) when makes_any t ->
      let slot =
        in_body t application_id Counterparts.symbol written
        |> in_file.type_of
        |> Ty.substitute (in_application t in_file application_id)
      in
      if Option.exists (Symbol.equal symbol) (Ty.abstract slot.ty) then None
      else Some slot
  | Some _ | None -> None

let body t in_file id =
  match (Body_id.unapply id, t.first) with
  | Some (application_id, written), Some first -> (
      let counterpart = Counterparts.body ~type_of:in_file.type_of in
      let within = in_application t in_file application_id in
      let in_body = in_body t application_id counterpart written in
      match (Body_id.unapply in_body, Body_id.owner in_body) with
      | None, Functor _ ->
          let made = Body_id.apply in_body application_id in
          let used_at =
            Functor_map.find_opt application_id.functor_ t.defined_at
            |> Option.value ~default:first
          in
          in_file.instantiate made ~of_:in_body ~used_at within;
          Some made
      | _ -> Some (within.body in_body))
  | Some _, None | None, _ -> None
