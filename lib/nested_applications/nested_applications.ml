module Body_id = Symbol.Body_id
module Instance_id = Symbol.Instance_id
module Application = Symbol.Application
module Applications = Application.Map
module Functors = Application.Functor_map

(* Raised for an application only while [add_those_in_bodies] looks for more. *)
exception Not_known_yet

type 'ty given_functor = {
  applied : Application.t;
  type_made : Symbol.t -> 'ty option;
  body_made : Body_id.t -> Body_id.t option;
}

type 'ty arguments = {
  type_of : Symbol.t -> 'ty option;
  body_of : Body_id.t -> Body_id.t option;
  argument_of : Instance_id.t -> Application.argument option;
  functor_of : Application.functor_ -> 'ty given_functor option;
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

(* Where a name is, when it is replaced. *)
type place =
  | In of Application.t  (** the body of the functor that is applied *)
  | In_given of { inner : Application.t; place : place }
      (** What is given for a functor of a parameter, where [inner] applies that
          in [place]. With `coll::sorted(elem)` for `c::sorted`, it is the
          `elem` in there, for the [inner] `c::sorted(int_ord)`. *)

(* What a parameter is that no application has an argument for. In what is given
   for a functor, as `coll::sorted(elem)` for `c::sorted`, the `elem` stays until
   `c::sorted` is applied. *)
type unknown_parameter = Is_wrong | Stays

(* The arguments of an application that is not written are not worked out before
   one is asked for: they are those of [inner], as they are in [place]. *)
type ('ty, 'written) known =
  | Written of 'written
  | Inside of ('ty, 'written) inside

and ('ty, 'written) inside = {
  inner : ('ty, 'written) known;
  place : place;
  unknown : unknown_parameter;
  found : 'ty found;
}

(* What was found for the names of the parameters. One name can lead to two of the
   application around it, and each of those to two again. *)
and 'ty found = {
  mutable known_types : 'ty option Symbol.Map.t;
  mutable known_bodies : Body_id.t option Body_id.Map.t;
  mutable known_arguments : Application.argument option Instance_id.Map.t;
}

type ('ty, 'written) t = {
  mutable applications : ('ty, 'written) known Applications.t;
      (** by the names that the arguments have where it is written *)
  mutable by_real_arguments : ('ty, 'written) known Applications.t;
  mutable without_real_arguments : Application.t list;
      (** those in [applications] that are not in [by_real_arguments] yet *)
  mutable is_adding : bool;  (** whether [add_those_in_bodies] is running *)
  mutable in_bodies : Application.t list Functors.t;
      (** the applications in the body of each functor *)
  with_real_arguments : Application.mapped;
  made_inside : Application.made_inside;
      (** what is in the body of an application, where an argument that is
          missing [Is_wrong] *)
}

let inside_of inner place ~unknown =
  let found =
    {
      known_types = Symbol.Map.empty;
      known_bodies = Body_id.Map.empty;
      known_arguments = Instance_id.Map.empty;
    }
  in
  Inside { inner; place; unknown; found }

let create () =
  {
    applications = Applications.empty;
    by_real_arguments = Applications.empty;
    without_real_arguments = [];
    is_adding = false;
    in_bodies = Functors.empty;
    with_real_arguments = Application.nothing_mapped ();
    made_inside = Application.nothing_made_inside ();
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

let with_real_arguments language { with_real_arguments = mapped; _ } =
  Application.map_arguments ~mapped ~functor_:(Fun.const None)
    language.real_argument

let made_inside t = function Is_wrong -> Some t.made_inside | Stays -> None

(* Adds each application of [without_real_arguments] by its real arguments too.

   Two applications can have the same ones. After `module c : Collections = coll;`
   these do, and a functor of the parameter is `coll::sorted` in the first and
   `c::sorted` in the second:

     module a = use(coll);
     module b = use(c);

   So this is another map, or one would take the place of the other. The types
   that the two make are the same, and any of them will do for those. *)
let rec add_with_real_arguments language t =
  match t.without_real_arguments with
  | [] -> ()
  | written :: rest ->
      let real = with_real_arguments language t written in
      let known = Applications.find written t.applications in
      t.without_real_arguments <- rest;
      t.by_real_arguments <- Applications.add real known t.by_real_arguments;
      add_with_real_arguments language t

let known_by_any_name language t id =
  match Applications.find_opt id t.applications with
  | Some _ as known -> known
  | None ->
      add_with_real_arguments language t;
      Applications.find_opt
        (with_real_arguments language t id)
        t.by_real_arguments

(* The argument that [find] has in the application [outer] or in one around it, or
   else what [other_name] gives. *)
let given_in_or_around ~arguments_of ~(outer : Application.t) ~other_name find =
  let rec search ({ functor_; _ } as id : Application.t) =
    match (Option.and_then find (arguments_of id), functor_.written_in) with
    | (Some _ as argument), _ -> argument
    | None, Application around -> search around
    | None, (Body_of _ | File_top) -> other_name ()
  in
  search outer

(* What [find] has for a functor or a parameter in the arguments of [outer], or in
   those of an application around it. *)
let given_in ~arguments_of outer find =
  given_in_or_around ~arguments_of ~outer ~other_name:(fun () -> None) find

(* Whether the body that has [outer] is that of a functor which is not applied, as
   for the `inner(elem)` of the example in the interface. *)
let rec is_in_body ({ functor_; _ } : Application.t) =
  match functor_.written_in with
  | File_top -> false
  | Body_of _ -> true
  | Application around -> is_in_body around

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

(* What [find] has for a name of a parameter in [place]. [step] says what an
   argument of an application is there, which the arguments of [outer] have been
   through already. If nothing is known of the name, it is [parameter]. *)
and argument_for :
    'found.
    ('ty, 'written) language ->
    ('ty, 'written) t ->
    place ->
    unknown:unknown_parameter ->
    parameter:'found ->
    step:(place -> unknown:unknown_parameter -> 'found -> 'found) ->
    find:(('ty, 'written) known -> 'found option) ->
    other_name:(unit -> 'found option) ->
    'found =
 fun language t place ~unknown ~parameter ~step ~find ~other_name ->
  let arguments_of = arguments_of language t in
  match place with
  | In outer -> (
      let other_name () = other_name () |> Option.map (step place ~unknown) in
      match
        (given_in_or_around ~arguments_of ~outer ~other_name find, unknown)
      with
      | Some argument, _ -> argument
      | None, Stays -> parameter
      | None, Is_wrong ->
          if not (is_in_body outer) then
            language.no_argument ~what:"a parameter that has no argument";
          parameter)
  | In_given { inner; place = around } -> (
      match given_in ~arguments_of inner find with
      | Some argument -> step around ~unknown argument
      | None ->
          argument_for language t around ~unknown:Stays ~parameter ~step ~find
            ~other_name)

and type_in language t symbol = function
  | Written written -> (language.arguments written).type_of symbol
  | Inside { inner; place; unknown; found } -> (
      match Symbol.Map.find_opt symbol found.known_types with
      | Some ty -> ty
      | None ->
          let ty =
            type_in language t symbol inner
            |> Option.map (type_in_place language t place ~unknown)
          in
          found.known_types <- Symbol.Map.add symbol ty found.known_types;
          ty)

and body_in language t id = function
  | Written written -> (language.arguments written).body_of id
  | Inside { inner; place; unknown; found } -> (
      match Body_id.Map.find_opt id found.known_bodies with
      | Some body -> body
      | None ->
          let body =
            body_in language t id inner
            |> Option.map (body_in_place language t place ~unknown)
          in
          found.known_bodies <- Body_id.Map.add id body found.known_bodies;
          body)

and argument_in language t instance = function
  | Written written -> (language.arguments written).argument_of instance
  | Inside { inner; place; unknown; found } -> (
      match Instance_id.Map.find_opt instance found.known_arguments with
      | Some argument -> argument
      | None ->
          let argument =
            argument_in language t instance inner
            |> Option.map (argument_in_place language t place ~unknown)
          in
          found.known_arguments <-
            Instance_id.Map.add instance argument found.known_arguments;
          argument)

and functor_in language t functor_ = function
  | Written written -> (language.arguments written).functor_of functor_
  | Inside { inner; place; unknown = _; found = _ } ->
      functor_in language t functor_ inner
      |> Option.map (given_in_place language t place)

and given_in_place language t place { applied; type_made; body_made } =
  let given = functors_given_in language t place in
  let step = step language t place ~given ~unknown:Stays in
  {
    applied =
      application_in_place language t place ~given ~unknown:Stays applied;
    type_made =
      (fun symbol -> type_made symbol |> Option.map (language.substitute step));
    body_made = (fun id -> body_made id |> Option.map step.body);
  }

(* [functor_given_in], but it looks for each functor only once. What is given in a
   place can lead through all the applications around it, as in a chain:

     module f1(m : Makes, e : Any) { module below = f0(m, e); }
     module f2(m : Makes, e : Any) { module below = f1(m, e); }
     module a = f2(coll, ints);

   There the `m::make` of `f0` is that of `f1`, then that of `f2`, and at last
   `coll::make`. An application, and each type and struct that it makes, ask for
   the same one, and so they are given one of these as [given]. *)
and functors_given_in language t place =
  let found = ref Functors.empty in
  fun functor_ ->
    match Functors.find_opt functor_ !found with
    | Some given -> given
    | None ->
        let given = functor_given_in language t place functor_ in
        found := Functors.add functor_ given !found;
        given

(* What is given in [place] for [functor_], if that is one of a parameter. *)
and functor_given_in language t place functor_ =
  let find = functor_in language t functor_ in
  let arguments_of = arguments_of language t in
  match place with
  | _ when not (Application.is_of_parameter functor_) -> None
  | In outer ->
      let other_name () =
        language.other_names.functor_of functor_
        |> Option.map (given_in_place language t place)
      in
      given_in_or_around ~arguments_of ~outer ~other_name find
  | In_given { inner; place = around } -> (
      match given_in ~arguments_of inner find with
      | Some given -> Some (given_in_place language t around given)
      | None -> functor_given_in language t around functor_)

and argument_in_place language t place ~unknown argument =
  let inside = argument_in_place language t place ~unknown in
  let functor_ = functor_in_place language t place in
  match (argument.identity, place) with
  | (File _ | C_headers _ | Module { written_in = File_top; _ }), _ -> argument
  | (Made_by _ | Module _), In outer ->
      Application.argument_inside ?made_inside:(made_inside t unknown) ~outer
        ~functor_ ~argument:inside argument
  | (Made_by _ | Module { written_in = Application _; _ }), In_given _ ->
      Application.map_argument ~functor_ inside argument
  (* It has been through the place already, as what is given. *)
  | Module { written_in = Body_of _; _ }, In_given _ -> argument
  | Parameter instance, _ ->
      argument_for language t place ~unknown ~parameter:argument
        ~step:(argument_in_place language t)
        ~find:(argument_in language t instance) ~other_name:(fun () ->
          language.other_names.argument_of instance)

(* What a functor in an argument is in [place], if it is one of a parameter. *)
and functor_in_place language t place =
  let given = functors_given_in language t place in
  fun functor_ ->
    given functor_
    |> Option.map (fun { applied = { functor_; _ }; _ } -> functor_)

(* If [inner] applies a functor of a parameter, it is what the one that is given
   for it applies, which has the parameters of both:

     c::sorted(int_ord)   --->   coll::sorted(elem)   --->   coll::sorted(int_ord)

   A type can have the application with the functor of the parameter, but with the
   arguments of [place]. So that one is known too:

     module use(c : Collections) {
         module keys(elem : Ord) {
             module set = c::sorted(elem);
             type Set = set::Set;             c::sorted(elem)::Set
         }
         module ints = keys(int_ord);         ints::Set, c::sorted(int_ord)::Set
     } *)
and application_in_place language t place ~given ~unknown inner =
  let argument = argument_in_place language t place ~unknown in
  let functor_ = functor_in_place language t place in
  let id =
    match place with
    | In outer ->
        Application.inside ?made_inside:(made_inside t unknown) ~outer ~functor_
          ~argument inner
    | In_given _ -> Application.map_arguments ~functor_ argument inner
  in
  if not (Applications.mem id t.applications) then
    arguments_of language t inner
    |> Option.iter (fun inner ->
        add_known t id (inside_of inner place ~unknown));
  match given inner.functor_ with
  | None -> id
  | Some { applied; _ } ->
      let place = In_given { inner; place } in
      application_in_place language t place
        ~given:(functors_given_in language t place)
        ~unknown applied

and type_in_place language t place ~unknown =
  language.substitute (step_in_place language t place ~unknown)

and body_in_place language t place ~unknown =
  (step_in_place language t place ~unknown).body

and step_in_place language t place ~unknown =
  let given = functors_given_in language t place in
  step language t place ~given ~unknown

(* What the names in the body of a functor, or in what is given for one, are in
   [place]. *)
and step language t place ~given ~unknown =
  let abstract symbol =
    match (Symbol.unapply symbol, Symbol.owner symbol, place) with
    | Some (inner, written), _, _ -> (
        match given inner.functor_ with
        | None ->
            application_in_place language t place ~given ~unknown inner
            |> Symbol.apply written |> language.opaque
        | Some { type_made; _ } -> (
            match type_made written with
            | Some ty ->
                type_in_place language t (In_given { inner; place }) ~unknown ty
            | None ->
                language.no_argument
                  ~what:"a type that the given functor does not have";
                language.opaque symbol))
    | None, Functor _, In outer -> language.opaque (Symbol.apply symbol outer)
    | None, Parameter _, _ ->
        argument_for language t place ~unknown
          ~parameter:(language.opaque symbol) ~step:(type_in_place language t)
          ~find:(type_in language t symbol) ~other_name:(fun () ->
            language.other_names.type_of symbol)
    | None, Functor _, In_given _
    | None, (In_file _ | Module _ | Module_type | Application _), _ ->
        language.opaque symbol
  in
  let body id =
    match (Body_id.unapply id, Body_id.owner id, place) with
    | Some (inner, written), _, _ -> (
        match given inner.functor_ with
        | None ->
            application_in_place language t place ~given ~unknown inner
            |> Body_id.apply written
        | Some { body_made; _ } -> (
            match body_made written with
            | Some body ->
                body_in_place language t
                  (In_given { inner; place })
                  ~unknown body
            | None ->
                language.no_argument
                  ~what:"a struct that the given functor does not have";
                id))
    | None, Functor _, In outer -> Body_id.apply id outer
    | None, Parameter _, _ ->
        argument_for language t place ~unknown ~parameter:id
          ~step:(body_in_place language t) ~find:(body_in language t id)
          ~other_name:(fun () -> language.other_names.body_of id)
    | None, Functor _, In_given _
    | None, (In_file _ | Module _ | Module_type | Application _), _ ->
        id
  in
  { abstract; body }

and application_inside language t ~outer =
  let place = In outer in
  application_in_place language t place
    ~given:(functors_given_in language t place)
    ~unknown:Is_wrong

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

let inside language t ~outer =
  step_in_place language t (In outer) ~unknown:Is_wrong

let argument_inside language t ~outer =
  argument_in_place language t (In outer) ~unknown:Is_wrong
