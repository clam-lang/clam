module Body_id = Symbol.Body_id
module Instance_id = Symbol.Instance_id
module Application = Symbol.Application
module Applications = Application.Map
module Functors = Application.Functor_map

(* Raised for an application only while [add_those_in_bodies] looks for more. *)
exception Not_known_yet

type 'ty arguments = {
  type_of : Symbol.t -> 'ty option;
  body_of : Body_id.t -> Body_id.t option;
  argument_of : Instance_id.t -> Application.argument option;
}

type 'ty step = { abstract : Symbol.t -> 'ty; body : Body_id.t -> Body_id.t }

type ('ty, 'written) language = {
  arguments : 'written -> 'ty arguments;
  opaque : Symbol.t -> 'ty;
  substitute : 'ty step -> 'ty -> 'ty;
  real_argument : Application.argument -> Application.argument;
  other_names : 'ty arguments;
  no_argument : what:string -> unit;
}

(* The arguments of an application that is not written are not worked out before
   one is asked for: they are those of [inner], as they are in [outer]. *)
type 'written known =
  | Written of 'written
  | Inside of { inner : 'written known; outer : Application.t }

type 'written t = {
  mutable applications : 'written known Applications.t;
  mutable without_real_arguments : Application.t list;
      (** those in [applications] that are only there as they are written *)
  mutable is_adding : bool;  (** whether [add_those_in_bodies] is running *)
  mutable in_bodies : Application.t list Functors.t;
      (** the applications in the body of each functor *)
}

let create () =
  {
    applications = Applications.empty;
    without_real_arguments = [];
    is_adding = false;
    in_bodies = Functors.empty;
  }

let add_known t id known =
  t.applications <- Applications.add id known t.applications;
  t.without_real_arguments <- id :: t.without_real_arguments

let add t ~in_body_of id written =
  add_known t id (Written written);
  Option.iter
    (fun functor_ ->
      t.in_bodies <-
        Functors.update functor_
          (fun others -> Some (id :: Option.value others ~default:[]))
          t.in_bodies)
    in_body_of

let with_real_arguments language =
  Application.map_arguments language.real_argument

(* Adds each application of [without_real_arguments] by its real arguments too. *)
let rec add_with_real_arguments language t =
  match t.without_real_arguments with
  | [] -> ()
  | written :: rest ->
      let real = with_real_arguments language written in
      let known = Applications.find written t.applications in
      t.without_real_arguments <- rest;
      t.applications <- Applications.add real known t.applications;
      add_with_real_arguments language t

let known_by_any_name language t id =
  match Applications.find_opt id t.applications with
  | Some _ as known -> known
  | None ->
      add_with_real_arguments language t;
      Applications.find_opt (with_real_arguments language id) t.applications

(* The argument that [find] has in the application [outer] or in one around it. If
   none has one, it is what [other_name] gives. A parameter of a functor that is
   not applied stays [parameter], as the `elem` in [inner(elem)] of the example in
   the interface. *)
let given_for language ~arguments_of ~(outer : Application.t) ~parameter
    ~other_name find =
  let rec search ({ functor_; _ } as id : Application.t) =
    match (Option.and_then find (arguments_of id), functor_.written_in) with
    | Some argument, _ -> argument
    | None, Application around -> search around
    | None, Body_of _ -> Option.value (other_name ()) ~default:parameter
    | None, File_top -> (
        match other_name () with
        | Some argument -> argument
        | None ->
            language.no_argument ~what:"a parameter that has no argument";
            parameter)
  in
  search outer

(* The arguments of the application [id], which can have been written with other
   names for them. *)
let rec arguments_of language t id =
  match known_by_any_name language t id with
  | Some _ as known -> known
  | None when t.is_adding -> raise Not_known_yet
  | None ->
      add_those_in_bodies language t;
      let known = known_by_any_name language t id in
      if Option.is_none known then
        language.no_argument ~what:"an application that was not read";
      known

and type_in language t symbol = function
  | Written written -> (language.arguments written).type_of symbol
  | Inside { inner; outer } ->
      type_in language t symbol inner
      |> Option.map (language.substitute (inside language t ~outer))

and body_in language t id = function
  | Written written -> (language.arguments written).body_of id
  | Inside { inner; outer } ->
      body_in language t id inner |> Option.map (inside language t ~outer).body

and argument_in language t instance = function
  | Written written -> (language.arguments written).argument_of instance
  | Inside { inner; outer } ->
      argument_in language t instance inner
      |> Option.map (argument_inside language t ~outer)

and argument_inside language t ~outer (argument : Application.argument) =
  match argument.identity with
  | File _ | C_headers _ | Module _ -> argument
  | Parameter instance ->
      let other_name () =
        language.other_names.argument_of instance
        |> Option.map (argument_inside language t ~outer)
      in
      argument_in language t instance
      |> given_for language ~arguments_of:(arguments_of language t) ~outer
           ~parameter:argument ~other_name

and application_inside language t ~outer inner =
  let id =
    Application.inside inner ~outer
      ~argument:(argument_inside language t ~outer)
  in
  if not (Applications.mem id t.applications) then
    arguments_of language t inner
    |> Option.iter (fun inner -> add_known t id (Inside { inner; outer }));
  id

and inside language t ~outer =
  let abstract symbol =
    match (Symbol.unapply symbol, Symbol.owner symbol) with
    | Some (inner, written), _ ->
        application_inside language t ~outer inner
        |> Symbol.apply written |> language.opaque
    | None, Functor _ -> language.opaque (Symbol.apply symbol outer)
    | None, Parameter _ ->
        let other_name () =
          language.other_names.type_of symbol
          |> Option.map (language.substitute (inside language t ~outer))
        in
        type_in language t symbol
        |> given_for language ~arguments_of:(arguments_of language t) ~outer
             ~parameter:(language.opaque symbol) ~other_name
    | None, (File | Module _ | Module_type | Application _) ->
        language.opaque symbol
  in
  let body id =
    match (Body_id.unapply id, Body_id.owner id) with
    | Some (inner, written), _ ->
        application_inside language t ~outer inner |> Body_id.apply written
    | None, Functor _ -> Body_id.apply id outer
    | None, Parameter _ ->
        let other_name () =
          language.other_names.body_of id
          |> Option.map (inside language t ~outer).body
        in
        body_in language t id
        |> given_for language ~arguments_of:(arguments_of language t) ~outer
             ~parameter:id ~other_name
    | None, (File | Module _ | Module_type | Application _) -> id
  in
  { abstract; body }

(* Adds the applications that those which are known have in them, at any depth.

   One can need another that is not known yet, as [f(int_ord)::g(elem)] below
   needs [f(int_ord)]:

     module map(elem : Ord) { module k = f(elem); module m = k::g(elem); }

   It then waits until there are more. *)
and add_those_in_bodies language t =
  let in_body_of (outer : Application.t) =
    Functors.find_opt outer.functor_ t.in_bodies
    |> Option.value ~default:[]
    |> List.map (fun inner -> (outer, inner))
  in
  let add_one (outer, inner) =
    match application_inside language t ~outer inner with
    | id -> Either.Left id
    | exception Not_known_yet -> Right (outer, inner)
  in
  let rec add ~seen applications =
    let before = t.applications in
    let added, waiting = List.partition_map add_one applications in
    if t.applications != before then
      let added = Application.Set.diff (Application.Set.of_list added) seen in
      add
        ~seen:(Application.Set.union seen added)
        (List.rev_append waiting
           (List.concat_map in_body_of (Application.Set.elements added)))
  in
  let known =
    Applications.bindings t.applications |> List.map (fun (id, _) -> id)
  in
  t.is_adding <- true;
  Fun.protect
    ~finally:(fun () -> t.is_adding <- false)
    (fun () ->
      add
        ~seen:(Application.Set.of_list known)
        (List.concat_map in_body_of known))
