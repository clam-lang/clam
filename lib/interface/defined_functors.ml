module Body_id = Symbol.Body_id
module Functor_map = Symbol.Application.Functor_map
module Applications = Symbol.Application.Map

type defined = {
  functor_id : Symbol.Application.functor_;
  definition : Modules.functor_definition;
}

type made_here = {
  parameters : Modules.paired list;
      (** those of the definition with those of the `.clmi` *)
  at : Source.Span.t;  (** where the definition is *)
}

type t = {
  shown : Counterparts.t;
      (** what each name that the `.clmi` declares is in the definition *)
  functors : made_here Functor_map.t;
  applications : Interface_intf.Types.names Applications.t;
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

let create functors ~types ~applications =
  let shown { definition = { declared; shown; _ }; _ } =
    Modules.pair_with declared shown
  in
  let made_here { functor_id; definition = { arguments; at; _ } } =
    let parameters =
      List.concat_map
        (fun ({ parameter; given; _ } : Modules.argument) ->
          Modules.pair_with parameter given)
        arguments
    in
    (functor_id, { parameters; at })
  in
  {
    shown = Counterparts.create (List.concat_map shown functors) ~types;
    functors = List.map made_here functors |> List.to_seq |> Functor_map.of_seq;
    applications = List.to_seq applications |> Applications.of_seq;
  }

(* A type of a parameter is what the application has for the one of the `.clmi`,
   as only that was known there:

     e::Key   --->   elem::Key   --->   int

   [parameters] has the first step, and [arguments] the second. *)
let of_argument { type_of; real; _ } ~parameters
    ~(arguments : Interface_intf.Types.names) symbol =
  let abstract symbol =
    Symbol.Map.find_opt symbol arguments.type_of
    |> Option.value ~default:(Ty.mutable_ (Abstract symbol))
  in
  let body id =
    Body_id.Map.find_opt id arguments.body_of |> Option.value ~default:id
  in
  Modules.counterpart parameters symbol
  |> Option.value ~default:symbol
  |> type_of
  |> Ty.substitute { whole = Ty.by_parts; abstract; body }
  |> Ty.substitute real

let body_of_argument { body_of_argument; real; _ } ~parameters
    ~(arguments : Interface_intf.Types.names) id =
  let of_interface =
    body_of_argument parameters id |> Option.value ~default:id
  in
  Body_id.Map.find_opt of_interface arguments.body_of
  |> Option.value ~default:of_interface
  |> real.body

(* What the types in the body of a functor are in the application [id]. *)
let rec in_application t in_file (id : Symbol.Application.t) : Ty.substitution =
  let { parameters; at } = Functor_map.find id.functor_ t.functors in
  let arguments =
    match Applications.find_opt id t.applications with
    | Some arguments -> arguments
    | None -> failwith "an application in another file that was not read"
  in
  let abstract symbol =
    match Symbol.owner symbol with
    | Functor _ -> Ty.mutable_ (Abstract (Symbol.apply symbol id))
    | Parameter _ -> of_argument in_file ~parameters ~arguments symbol
    | File | Module _ | Module_type | Application _ ->
        Ty.mutable_ (Abstract symbol)
  in
  let body body_id =
    match Body_id.owner body_id with
    | Functor _ ->
        let made = Body_id.apply body_id id in
        in_file.instantiate made ~of_:body_id ~used_at:at
          (in_application t in_file id);
        made
    | Parameter _ -> body_of_argument in_file ~parameters ~arguments body_id
    | File | Module _ | Module_type | Application _ -> body_id
  in
  { whole = Ty.by_parts; abstract; body }

let is_defined t ({ functor_; _ } : Symbol.Application.t) =
  Functor_map.mem functor_ t.functors

let type_of t in_file symbol =
  match Symbol.unapply symbol with
  | Some (id, declared) when is_defined t id ->
      Counterparts.symbol t.shown declared
      |> Option.map (fun shown ->
          in_file.type_of shown |> Ty.substitute (in_application t in_file id))
  | Some _ | None -> None

let body t in_file id =
  match Body_id.unapply id with
  | Some (application_id, declared) when is_defined t application_id ->
      Counterparts.body t.shown ~type_of:in_file.type_of declared
      |> Option.map (fun shown ->
          (in_application t in_file application_id).body shown)
  | Some _ | None -> None
