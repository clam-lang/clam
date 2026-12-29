open Interface_intf.Types
module Body_id = Symbol.Body_id

type names = { type_of : Symbol.t -> Ty.slot; value : Symbol.t -> value option }

type known = {
  wanted : names;
  found : names;
  body : Body_id.t -> Body_id.t;
  structs : Ty.structs;
  enums : Ty.enums;
}

type state = {
  known : known;
  pairs : Modules.paired list;  (** of the result with the implementation *)
  mutable bodies : Body_id.t Body_id.Map.t;
      (** what each body of the result is in the implementation *)
}

let is_of_result st id =
  List.exists
    (fun ({ declared; _ } : Modules.paired) -> Modules.has_body declared id)
    st.pairs

let real_type st symbol =
  Modules.counterpart st.pairs symbol
  |> Option.value ~default:symbol
  |> st.known.found.type_of

(* A body of the result stays, so that [same_body] can say what it is. *)
let of_wanted st : Ty.substitution =
  {
    abstract = real_type st;
    body = (fun id -> if is_of_result st id then id else st.known.body id);
  }

let of_found st : Ty.substitution =
  { abstract = st.known.found.type_of; body = st.known.body }

let same_enumerator (a : Ty.enumerator) (b : Ty.enumerator) =
  String.equal a.name b.name && Z.equal a.value b.value

let same_bits (a : Ty.bits option) (b : Ty.bits option) =
  match (a, b) with
  | None, None -> true
  | Some a, Some b -> a.width = b.width && Ty.agrees a.laid_out_as b.laid_out_as
  | Some _, None | None, Some _ -> false

(* Whether [wanted], a struct or enum in a type of the result, is [found]. What it
   stands for is noted once and then only looked up: by [pair_named] for one that
   a `type` names, and here for one that is written inside another type, as

     type Line = struct { struct { int x; } from; };

   It is noted before the members are compared, as they can have a pointer to
   the struct itself in them. *)
let rec same_body st wanted found =
  if not (is_of_result st wanted) then Body_id.equal wanted found
  else
    match Body_id.Map.find_opt wanted st.bodies with
    | Some body -> Body_id.equal body found
    | None ->
        st.bodies <- Body_id.Map.add wanted found st.bodies;
        Option.is_none (difference st wanted found)

and same_slot st wanted found =
  Ty.slots_agree_with ~same_body:(same_body st)
    (Ty.substitute (of_wanted st) wanted)
    (Ty.substitute (of_found st) found)

and difference st wanted found : Mismatch.body option =
  let { structs; enums; _ } = st.known in
  let body = Body_id.Map.find_opt in
  match (body wanted enums, body found enums) with
  | Some wanted, Some found ->
      if List.equal same_enumerator wanted found then None else Some Enumerators
  | Some _, None | None, Some _ -> Some Only_one_is_an_enum
  | None, None -> (
      match (body wanted structs, body found structs) with
      | Some (Members wanted), Some (Members found)
      | Some (Alternatives wanted), Some (Alternatives found) ->
          if wanted.packing = found.packing then
            members_difference st wanted.members found.members
          else Some Packing
      | Some (Cases wanted), Some (Cases found) ->
          if Integer.equal wanted.tag found.tag then
            members_difference st wanted.cases found.cases
          else Some Tags
      | _, None -> Some Not_in_header
      | _ -> Some Kinds)

and members_difference st wanted found =
  let names = List.map (fun (member : Ty.member) -> member.name) in
  if List.equal (Option.equal String.equal) (names wanted) (names found) then
    List.combine wanted found
    |> List.find_map (fun (wanted, found) -> member_difference st wanted found)
  else Some (Member_names { wanted; found })

and member_difference st (wanted : Ty.member) (found : Ty.member) :
    Mismatch.body option =
  if not (same_slot st wanted.slot found.slot) then
    Some (Member_type { member = wanted; found = found.slot })
  else if
    same_bits wanted.bits found.bits && wanted.is_unaligned = found.is_unaligned
  then None
  else Some (Member_bits wanted)

let different_values (wanted : Ty.t) (found : Ty.t) : Mismatch.body option =
  match (wanted, found) with
  | Enum { underlying = wanted; _ }, Enum { underlying = found; _ }
    when not (Integer.equal wanted found) ->
      Some (Underlying { wanted; found })
  | _ -> None

let own_body st ty =
  Ty.body_id ty
  |> Option.and_then (fun id -> if is_of_result st id then Some id else None)

let is_named_by id symbol =
  Body_id.name id |> Option.exists (String.equal (Symbol.name symbol))

(* A type with a body stands for the one of its name, whatever is compared
   first. With another name for it,

     type Point = struct { int x; };
     type Place = Point;

   `Point` decides, and `Place` then has to be the same type. *)
let pair_named st (wanted : Symbol.t) found =
  match
    ( own_body st (st.known.wanted.type_of wanted).ty,
      Ty.body_id (st.known.found.type_of found).ty )
  with
  | Some body, Some found
    when is_named_by body wanted || not (Body_id.Map.mem body st.bodies) ->
      st.bodies <- Body_id.Map.add body found st.bodies
  | _ -> ()

let stands_for_another st wanted found =
  Body_id.Map.find_opt wanted st.bodies
  |> Option.exists (fun body -> not (Body_id.equal body found))

let match_type st (wanted : Symbol.t) found : Mismatch.t option =
  let slot = st.known.wanted.type_of wanted in
  let found = st.known.found.type_of found in
  let is_abstract =
    Ty.abstract slot.ty |> Option.exists (Symbol.equal wanted)
  in
  match (own_body st slot.ty, Ty.body_id found.ty) with
  | _ when is_abstract -> None
  | Some wanted, Some found_body when stands_for_another st wanted found_body ->
      Some (Type { wanted = slot; found })
  | Some wanted_body, Some found_body when slot.access = found.access ->
      let body =
        match different_values slot.ty found.ty with
        | Some body -> Some body
        | None -> difference st wanted_body found_body
      in
      Option.map (fun body -> Mismatch.Body body) body
  | _ ->
      if same_slot st slot found then None
      else Some (Type { wanted = slot; found })

(* The enumerators of an enum are compared with it. *)
let match_value st wanted found : Mismatch.t option =
  let is_native = function Native -> true | C_symbol | C_header _ -> false in
  match (st.known.wanted.value wanted, st.known.found.value found) with
  | Some { linkage = C_symbol; _ }, Some { linkage; _ } when is_native linkage
    ->
      Some Not_extern
  | Some { kind = Function wanted; _ }, Some { kind = Function found; _ } ->
      if
        Ty.signatures_agree_with ~same_body:(same_body st)
          (Ty.substitute_signature (of_wanted st) wanted)
          (Ty.substitute_signature (of_found st) found)
      then None
      else Some (Signature { wanted; found })
  | ( Some { kind = Variable wanted; _ },
      Some
        {
          kind = Variable found | Expression { slot = found; gives = Place };
          _;
        } ) ->
      if same_slot st wanted found then None else Some (Type { wanted; found })
  | ( Some { kind = Variable _; _ },
      Some { kind = Expression { gives = Value; _ }; _ } ) ->
      Some Only_a_value
  | Some { kind = Variable _; _ }, Some { kind = Function _ | Constant _; _ }
  | ( Some { kind = Function _; _ },
      Some { kind = Variable _ | Constant _ | Expression _; _ } ) ->
      failwith "a value of another kind than `Modules` found"
  | Some { kind = Constant _ | Expression _; _ }, _ | None, _ | _, None -> None

(* The name of [symbol] with the modules that it is inside in the module type:
   `inner::Key`, for the `Key` of `module inner : T;`. *)
let written_name symbol =
  let inside =
    match Symbol.owner symbol with
    | Module (_ :: inside)
    | Parameter (_ :: inside)
    | Functor { path = _ :: inside; _ } ->
        inside
    | Module [] | Parameter [] | Functor { path = []; _ } | File | Module_type
      ->
        []
  in
  String.concat "::" (inside @ [ Symbol.name symbol ])

(* Compares the two modules of each pair. It gives what was compared, and an error
   for each that differs. *)
let match_pairs st ~at ~(compared_with : Mismatch.compared_with) =
  let types, values =
    st.pairs
    |> List.concat_map (fun ({ declared; _ } : Modules.paired) ->
        Modules.entities declared)
    |> List.filter_map (fun ({ symbol; kind; _ } : Modules.entity) ->
        Modules.counterpart st.pairs symbol
        |> Option.map (fun found -> (kind, (symbol, found))))
    |> List.partition_map (fun ((kind : Modules.entity_kind), pair) ->
        match kind with
        | Type -> Left pair
        | Function | Variable | Constant -> Right pair)
  in
  let mismatches match_ =
    List.filter_map (fun (wanted, found) ->
        match_ st wanted found
        |> Option.map
             (Mismatch.diagnostic ~name:(written_name wanted) ~compared_with ~at))
  in
  List.iter (fun (wanted, found) -> pair_named st wanted found) types;
  (types, values, mismatches match_type types @ mismatches match_value values)

let run known ~at ~result ~implementation =
  let pairs = Modules.pair_with result implementation in
  let st = { known; pairs; bodies = Body_id.Map.empty } in
  let types, values, diagnostics =
    match_pairs st ~at ~compared_with:Implementation
  in
  let types =
    List.map (fun (symbol, found) -> (symbol, known.found.type_of found)) types
  in
  ( {
      type_of = Symbol.Map.of_list types;
      symbol_of = Symbol.Map.of_list values;
      body_of = st.bodies;
    },
    diagnostics )

let given_types known ~at pairs =
  let st = { known; pairs; bodies = Body_id.Map.empty } in
  let _, _, diagnostics = match_pairs st ~at ~compared_with:Given_type in
  (st.bodies, diagnostics)
