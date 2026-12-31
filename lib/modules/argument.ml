open Module_contents
module Module_id = Symbol.Module_id

let identity m : Symbol.Application.identity =
  match m.bodies with
  | Of_file when Module_id.equal m.id Module_id.c -> C_headers m.header_files
  | Of_file -> File m.id
  | Instance { applied = Some { in_body = Some { identity; _ }; _ }; _ } ->
      identity
  | Instance { instance; owner = Parameter _; _ } -> Parameter instance
  | Instance { instance; owner; _ } | Module_body { instance; owner; _ } ->
      let written_in : Symbol.Application.written_in =
        match owner with
        | Functor { functor_; _ } -> Body_of functor_
        | In_file _ | Module _ | Module_type | Parameter _ | Application _ ->
            File_top
      in
      Module { instance; written_in }
  | Written_in _ -> failwith "a module type that is not a module"

let inside m =
  match m.bodies with
  | Instance { applied = Some { in_body = Some { inside; _ }; _ }; _ } -> inside
  | Instance { owner = Functor { path; _ }; _ }
  | Module_body { owner = Functor { path; _ }; _ } ->
      List.map (fun name -> Symbol.Application.Name name) path
  | Instance { owner; _ } | Module_body { owner; _ } ->
      Symbol.Owner.segments owner
  | Of_file | Written_in _ -> []

let of_module m : Symbol.Application.argument =
  { identity = identity m; inside = inside m }

let make ~parameter ~given ~at =
  let identity { path; other; _ } = (path, of_module other) in
  {
    parameter;
    given;
    identities = pair_with parameter given |> List.map identity |> Paths.of_list;
    at;
  }

let identity { identities; _ } = Paths.find [] identities

let of_parameters arguments =
  let of_pair identities { path; declared; other } =
    instance_id declared
    |> Option.map (fun instance ->
        ( instance,
          Paths.find_opt path identities
          |> Option.value ~default:(of_module other) ))
  in
  arguments
  |> List.concat_map (fun { parameter; given; identities; _ } ->
      pair_with parameter given |> List.filter_map (of_pair identities))
  |> Symbol.Instance_id.Map.of_list
