open Interface_intf.Types
module Body_id = Symbol.Body_id

type names = { type_of : Symbol.t -> Ty.slot; value : Symbol.t -> value option }

type known = {
  loaded : Modules.Loaded.t;
  wanted : names;
  found : names;
  body : Body_id.t -> Body_id.t;
  structs : Ty.structs;
  enums : Ty.enums;
}

let known_with (names : Interface_intf.Types.names) known =
  let real : Ty.substitution =
    {
      abstract =
        (fun symbol ->
          Symbol.Map.find_opt symbol names.type_of
          |> Option.value ~default:(Ty.mutable_ (Abstract symbol)));
      body =
        (fun id ->
          Body_id.Map.find_opt id names.body_of |> Option.value ~default:id);
      whole = Ty.by_parts;
    }
  in
  let in_names { type_of; value } =
    {
      type_of = (fun symbol -> Ty.substitute real (type_of symbol));
      value = (fun symbol -> Option.map (Value.substitute real) (value symbol));
    }
  in
  {
    known with
    wanted = in_names known.wanted;
    found = in_names known.found;
    body = (fun id -> known.body id |> real.body);
  }

type mismatch = {
  declared : Symbol.t;
  given : Symbol.t;
  diagnostic : Source.Diagnostic.t;
}

(** Whether one has to have everything that the other has, or be the same. *)
type strictness = At_least | Exactly

type state = {
  known : known;
  strictness : strictness;
  compared : Modules.paired list;
      (** the result with the implementation, or a module type in the one with
          that in the other *)
  pairs : Modules.paired list;  (** [compared], and what is around it *)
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
    whole = Ty.by_parts;
    abstract = real_type st;
    body = (fun id -> if is_of_result st id then id else st.known.body id);
  }

let of_found st : Ty.substitution =
  {
    whole = Ty.by_parts;
    abstract = st.known.found.type_of;
    body = st.known.body;
  }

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
          members_difference st wanted.members found.members
      | Some (Cases wanted), Some (Cases found) ->
          if Integer.equal wanted.tag found.tag then
            members_difference st wanted.cases found.cases
          else Some Tags
      | _, None -> Some Not_in_header
      | _ -> Some Kinds)

and members_difference st wanted found =
  let wanted = Iarray.to_list wanted and found = Iarray.to_list found in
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

type compared = {
  name : string;  (** from the outermost module type: `inner::Key` *)
  kind : Modules.entity_kind;  (** of [wanted] *)
  declared : Modules.t;  (** the module type that [wanted] is in *)
  wanted : Symbol.t;
  found : Symbol.t;
}

(* Whether the type [symbol] of the module [declared] is defined with the body
   [id]. A module inside can have a type of that name too, for a body that is not
   its own. *)
let is_defined_with declared symbol id =
  Modules.has_body declared id
  && Body_id.name id |> Option.exists (String.equal (Symbol.name symbol))

(* A type with a body stands for the one that it is defined as, whatever is
   compared first. With another name for it,

     type Point = struct { int x; };
     type Place = Point;

   `Point` decides, and `Place` then has to be the same type. *)
let pair_named st { declared; wanted; found; _ } =
  match
    ( own_body st (st.known.wanted.type_of wanted).ty,
      Ty.body_id (st.known.found.type_of found).ty )
  with
  | Some body, Some found
    when is_defined_with declared wanted body
         || not (Body_id.Map.mem body st.bodies) ->
      st.bodies <- Body_id.Map.add body found st.bodies
  | _ -> ()

let stands_for_another st wanted found =
  Body_id.Map.find_opt wanted st.bodies
  |> Option.exists (fun body -> not (Body_id.equal body found))

(* A module type can only have a pointer to an abstract type, which would be a
   function pointer if the type was one of functions.

   One type can be compared several times. In a parameter with

     module order : Any;
     module again = order;

   the `Key` of `again` is the one of `order`, which is compared first. *)
let match_abstract st abstract (found : Ty.slot) : Mismatch.t option =
  match found.ty with
  | Function signature -> Some (Function_for_abstract { abstract; signature })
  | _ ->
      let real = real_type st abstract in
      let of_module = Ty.substitute (of_found st) in
      if Ty.slots_agree (of_module real) (of_module found) then None
      else Some (Type { wanted = real; found })

let match_type st (wanted : Symbol.t) found : Mismatch.t option =
  let slot = st.known.wanted.type_of wanted in
  let found = st.known.found.type_of found in
  let is_abstract =
    Ty.abstract slot.ty |> Option.exists (Symbol.equal wanted)
  in
  match (own_body st slot.ty, Ty.body_id found.ty) with
  | _ when is_abstract -> match_abstract st wanted found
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

(* A constant is compared by its type, and then by its value. The enumerators of
   an enum are compared with it, but a `constexpr` of the enum's type is compared
   by its value. *)
let match_constant st (wanted : constant) (found : constant) : Mismatch.t option
    =
  let wanted_slot = Ty.mutable_ (Value.constant_type wanted)
  and found_slot = Ty.mutable_ (Value.constant_type found) in
  let same_value =
    match (wanted, found) with
    | Integer_constant a, Integer_constant b -> Z.equal a.value b.value
    | Floating_constant a, Floating_constant b -> a.value = b.value
    | Bool_constant a, Bool_constant b -> Bool.equal a b
    | Enum_constant a, Enum_constant b -> Z.equal a.value b.value
    | ( ( Integer_constant _ | Floating_constant _ | Bool_constant _
        | Enum_constant _ | Null | C_string _ | Enumerator _ ),
        _ ) ->
        true
  in
  match wanted with
  | Enumerator _ -> None
  | Integer_constant _ | Floating_constant _ | Bool_constant _ | Enum_constant _
  | Null | C_string _ ->
      if not (same_slot st wanted_slot found_slot) then
        Some (Type { wanted = wanted_slot; found = found_slot })
      else if not same_value then Some (Constant_value { wanted; found })
      else None

(* The member of the module type is the first declaration of the function, as a
   `.clmi` is of its `.clm`, so the two agree as [Function_declarations] says.
   The type of the function can be a subtype of that of the member, as a caller
   keeps the promises of the member:

     module type Copier { void copy(char* restrict to, const char* restrict from); }

     module plain {
         void copy(char* to, const char* from) { *to = *from; }     fine: matches `Copier`
     }

   In the same way a function that is `noreturn` can stand for a member that is
   not, and not the other way round: what follows a call of the member is not
   reachable.

   Two module types that must be the same, as one inside each of the two
   compared ([Exactly]), have the same types and are both `noreturn` or
   neither. *)
let match_function st (wanted : function_) (found : function_) :
    Mismatch.t option =
  let same_body = same_body st
  and wanted_signature = Ty.substitute_signature (of_wanted st) wanted.signature
  and found_signature = Ty.substitute_signature (of_found st) found.signature in
  let matches =
    match st.strictness with
    | At_least ->
        Ty.is_subtype_with
          ~same_body:(fun found wanted -> same_body wanted found)
          (Function found_signature) (Function wanted_signature)
    | Exactly ->
        Ty.signatures_agree_with ~same_body wanted_signature found_signature
  in
  if matches then
    match (wanted.returns, found.returns, st.strictness) with
    | Never_returns, Returns, (At_least | Exactly) -> Some Not_noreturn
    | Returns, Never_returns, Exactly -> Some Only_noreturn_in_module
    | Returns, Never_returns, At_least
    | Returns, Returns, _
    | Never_returns, Never_returns, _ ->
        Function_declarations.first_name_difference ~earlier:wanted ~later:found
        |> Option.map (fun difference -> Mismatch.Param_name difference)
  else Some (Signature { wanted = wanted.signature; found = found.signature })

let match_value st wanted found : Mismatch.t option =
  let is_native = function Native -> true | C_symbol | C_header _ -> false in
  match (st.known.wanted.value wanted, st.known.found.value found) with
  | Some { linkage = C_symbol; _ }, Some { linkage; _ } when is_native linkage
    ->
      Some Not_extern
  | Some { linkage; _ }, Some { linkage = C_symbol; _ }
    when is_native linkage && st.strictness = Exactly ->
      Some Only_extern_in_module
  | ( Some { kind = Function wanted; _ },
      Some ({ kind = Function found; _ } as value) ) -> (
      match Value.only_called value with
      | Some type_in_c -> Some (Only_called { type_in_c })
      | None -> match_function st wanted found)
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
  | Some { kind = Constant wanted; _ }, Some { kind = Constant found; _ } ->
      match_constant st wanted found
  | Some { kind = Constant _ | Expression _; _ }, _ | None, _ | _, None -> None

let written_name path symbol = String.concat "::" (path @ [ Symbol.name symbol ])

(* Each type of the result as the one that the implementation has for it. *)
let counterparts st bodies : Ty.substitution =
  {
    whole = Ty.by_parts;
    abstract =
      (fun symbol ->
        Modules.counterpart st.pairs symbol |> Option.value ~default:symbol
        |> fun symbol -> Ty.mutable_ (Abstract symbol));
    body =
      (fun id -> Body_id.Map.find_opt id bodies |> Option.value ~default:id);
  }

(* Compares the two modules of each pair. It gives what was compared, and an error
   for each that differs. *)
let match_pairs st ~at ~(compared_with : Mismatch.compared_with) =
  let types, values =
    st.compared
    |> List.concat_map (fun ({ path; declared; other } : Modules.paired) ->
        Modules.entities declared
        |> List.filter_map
             (fun ({ symbol = wanted; kind; _ } : Modules.entity) ->
               let name = written_name path wanted in
               Modules.symbol_in other wanted
               |> Option.map (fun found ->
                   { name; kind; declared; wanted; found })))
    |> List.partition_map (fun (pair : compared) ->
        match pair.kind with
        | Type -> Left pair
        | Function | Variable | Constant -> Right pair)
  in
  List.iter (pair_named st) types;
  let counterparts = counterparts st st.bodies in
  let mismatches match_ =
    List.filter_map (fun { name; wanted; found; _ } ->
        match_ st wanted found
        |> Option.map (fun mismatch ->
            {
              declared = wanted;
              given = found;
              diagnostic =
                Mismatch.diagnostic ~name ~compared_with ~counterparts
                  ~enums:st.known.enums ~at mismatch;
            }))
  in
  (types, values, mismatches match_type types @ mismatches match_value values)

(* Compares the module types inside those that [st] compares:

     module type Outer {              module a, for x : Outer
         type T;                          type T = int;
         module type In {                 module type In {
             type Item;                       type Item;
             T* get(Item* item);              int* get(Item* item);
         }                                }
     }

   Around `In`, `x::T` stands for `int`, so [pairs] keeps the outer ones. In it,
   the two `Item`s are the same. That is only so for this comparison, so nothing
   of it is kept. *)
let rec match_module_types st ~at ~compared_with =
  let loaded = st.known.loaded in
  let functors =
    match st.strictness with
    | At_least -> []
    | Exactly -> List.concat_map (Modules.paired_functors ~loaded) st.compared
  in
  Modules.pair_module_types ~loaded st.compared
  @ List.map (Modules.pair_functor ~loaded) functors
  |> List.concat_map (fun compared ->
      let st =
        { st with strictness = Exactly; compared; pairs = compared @ st.pairs }
      in
      let _, _, mismatches = match_pairs st ~at ~compared_with in
      mismatches @ match_module_types st ~at ~compared_with)

(* What each name of the result that was compared stands for. An enumerator is only
   its value, and stands for nothing. *)
let real_names (known : known) types values bodies : Interface_intf.Types.names
    =
  let type_of { wanted; found; _ } = (wanted, known.found.type_of found) in
  let symbol_of { kind; wanted; found; _ } =
    match (kind : Modules.entity_kind) with
    | Function | Variable -> Some (wanted, found)
    | Constant -> None
    | Type -> failwith "a type among the values"
  in
  {
    type_of = List.map type_of types |> Symbol.Map.of_list;
    symbol_of = List.filter_map symbol_of values |> Symbol.Map.of_list;
    body_of = bodies;
  }

let start known pairs =
  {
    known;
    strictness = At_least;
    compared = pairs;
    pairs;
    bodies = Body_id.Map.empty;
  }

let run known ~at ~compared_with ~result ~implementation =
  let st =
    start known (Modules.pair_with ~loaded:known.loaded result implementation)
  in
  let types, values, mismatches = match_pairs st ~at ~compared_with in
  ( real_names known types values st.bodies,
    mismatches @ match_module_types st ~at ~compared_with )

type argued = {
  before : Modules.paired list;
  bodies_before : Body_id.t Body_id.Map.t;
  types_before : compared list;
  values_before : compared list;
  found_wrong : mismatch list;
}

(* The types that a module type asks for, with the arguments that are known in
   the place of their parameters: for `HashOf<Key = ord::Key>` it is an `int` once
   `ord` is `int_ord`, also in a message. *)
let with_arguments before bodies_before (known : known) =
  let abstract symbol =
    match Modules.counterpart before symbol with
    | Some given -> known.found.type_of given
    | None -> Ty.mutable_ (Abstract symbol)
  in
  let body id =
    Body_id.Map.find_opt id bodies_before |> Option.value ~default:id
  in
  let given : Ty.substitution = { whole = Ty.by_parts; abstract; body } in
  let type_of symbol = Ty.substitute given (known.wanted.type_of symbol) in
  let value symbol =
    known.wanted.value symbol |> Option.map (Value.substitute given)
  in
  { known with wanted = { type_of; value } }

(* The names of [pairs] as they are written from outside of the module at [path]. *)
let inside path =
  List.map (fun (pair : Modules.paired) ->
      { pair with path = path @ pair.path })

(* An argument of the definition of a functor is named by the parameter, as
   `e::Key`. *)
let compared_argument ~loaded ~(compared_with : Mismatch.compared_with) ~path
    ({ parameter; given; _ } : Modules.argument) =
  let pairs =
    Modules.pair_with ~loaded parameter (Modules.Loaded.at given loaded)
  in
  match compared_with with
  | Parameter_declared_in _ ->
      path @ Symbol.Owner.path (Modules.owner parameter)
      |> Fun.flip inside pairs
  | Implementation | Given_type | Definition -> pairs

let arguments ~compared_with ~path known arguments =
  let match_one
      { before; bodies_before; types_before; values_before; found_wrong }
      ({ at; _ } as argument : Modules.argument) =
    let compared =
      compared_argument ~loaded:known.loaded ~compared_with ~path argument
    in
    let pairs = compared @ before in
    let st =
      {
        (start (with_arguments before bodies_before known) compared) with
        pairs;
        bodies = bodies_before;
      }
    in
    let types, values, mismatches = match_pairs st ~at ~compared_with in
    {
      before = pairs;
      bodies_before = st.bodies;
      types_before = types @ types_before;
      values_before = values @ values_before;
      found_wrong =
        found_wrong @ mismatches @ match_module_types st ~at ~compared_with;
    }
  in
  let { types_before; values_before; bodies_before; found_wrong; before = _ } =
    List.fold
      ~init:
        {
          before = [];
          bodies_before = Body_id.Map.empty;
          types_before = [];
          values_before = [];
          found_wrong = [];
        }
      match_one arguments
  in
  (real_names known types_before values_before bodies_before, found_wrong)

let given_types known ~at pairs =
  let st = start known pairs in
  let _, _, mismatches = match_pairs st ~at ~compared_with:Given_type in
  (st.bodies, mismatches)

(* What is found, with each type of a parameter of the definition as the one that
   the interface has for it. *)
let with_parameters_of_interface
    ({ type_of; body_of; symbol_of = _ } : Interface_intf.Types.names)
    ({ found; body; _ } as known : known) =
  let abstract symbol =
    Symbol.Map.find_opt symbol type_of
    |> Option.value ~default:(Ty.mutable_ (Abstract symbol))
  in
  let of_interface id =
    Body_id.Map.find_opt id body_of |> Option.value ~default:id
  in
  let substitution : Ty.substitution =
    { whole = Ty.by_parts; abstract; body = of_interface }
  in
  {
    known with
    found =
      {
        type_of =
          (fun symbol -> Ty.substitute substitution (found.type_of symbol));
        value =
          (fun symbol ->
            found.value symbol |> Option.map (Value.substitute substitution));
      };
    body = (fun id -> of_interface (body id));
  }

let functor_definition ~compared_with ~path known ~parameters
    ({ arguments = _; declared; shown; at } : Modules.functor_definition) =
  let st =
    start
      (with_parameters_of_interface parameters known)
      (Modules.pair_with ~loaded:known.loaded declared shown |> inside path)
  in
  let types, values, mismatches = match_pairs st ~at ~compared_with in
  let of_definition =
    Body_id.Map.fold
      (fun own of_interface -> Body_id.Map.add of_interface own)
      parameters.body_of Body_id.Map.empty
  in
  let bodies =
    Body_id.Map.map
      (fun id ->
        Body_id.Map.find_opt id of_definition |> Option.value ~default:id)
      st.bodies
  in
  ( real_names known types values bodies,
    mismatches @ match_module_types st ~at ~compared_with )
