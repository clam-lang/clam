open Module_contents
module Module_id = Symbol.Module_id

let segment name = Symbol.Application.Name name

(* [written_in] is for a module in the body of a functor that is not applied, which
   the owner then says. *)
let written ~instance ~owner ~written_in : Symbol.Application.argument =
  let inside =
    match (owner : Symbol.Owner.t) with
    | Functor { path; _ } -> List.map segment path
    | In_file _ | Module _ | Module_type | Parameter _ | Application _ ->
        Symbol.Owner.segments owner
  in
  { identity = Module { instance; written_in }; inside }

let written_in_functor (owner : Symbol.Owner.t) : Symbol.Application.written_in
    =
  match owner with
  | Functor { functor_; _ } -> Body_of functor_
  | In_file _ | Module _ | Module_type | Parameter _ | Application _ -> File_top

(* What the whole body declares has no name there. *)
let of_application { application; of_ } : Symbol.Application.argument =
  match of_ with
  | Instance { owner = Functor { path = []; _ }; _ } | Written_in _ ->
      { identity = Made_by application; inside = [] }
  | Instance { instance; owner; _ } | Module_body { instance; owner; _ } ->
      written ~instance ~owner ~written_in:(Application application)
  | Of_file -> failwith "a file in the body of a functor"

let of_module m : Symbol.Application.argument =
  match m.bodies with
  | Of_file when Module_id.equal m.id Module_id.c ->
      { identity = C_headers m.header_files; inside = [] }
  | Of_file -> { identity = File m.id; inside = [] }
  | Instance { applied = Some applied; _ } -> of_application applied
  | Instance { instance; owner = Parameter _ as owner; _ } ->
      { identity = Parameter instance; inside = Symbol.Owner.segments owner }
  | Instance { instance; owner; _ } | Module_body { instance; owner; _ } ->
      written ~instance ~owner ~written_in:(written_in_functor owner)
  | Written_in _ -> failwith "a module type that is not a module"

let of_place : t place -> Symbol.Application.argument = function
  | Here m -> of_module m
  | File module_id -> { identity = File module_id; inside = [] }
  | Headers { files; _ } -> { identity = C_headers files; inside = [] }

let make ~loaded ~parameter ~given ~at =
  let identity { path; other; _ } = (path, of_module other) in
  {
    parameter;
    given = place ~loaded given;
    identities =
      pair_with ~loaded parameter given |> List.map identity |> Paths.of_list;
    at;
  }

let identity { identities; _ } = Paths.find [] identities

let of_parameters ~loaded arguments =
  let of_pair identities { path; declared; other } =
    instance_id declared
    |> Option.map (fun instance ->
        ( instance,
          Paths.find_opt path identities
          |> Option.value ~default:(of_module other) ))
  in
  arguments
  |> List.concat_map (fun { parameter; given; identities; _ } ->
      pair_with ~loaded parameter (Loaded.at given loaded)
      |> List.filter_map (of_pair identities))
  |> Symbol.Instance_id.Map.of_list
