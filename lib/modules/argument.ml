open Module_contents
module Module_id = Symbol.Module_id

let identity m : Symbol.Application.identity =
  match m.bodies with
  | Of_file when Module_id.equal m.id Module_id.c -> C_headers m.header_files
  | Of_file -> File m.id
  | Instance { instance; owner = Parameter _; _ } -> Parameter instance
  | Instance { instance; _ } | Module_body { instance; _ } -> Module instance
  | Written_in _ -> failwith "a module type that is not a module"

let inside m =
  match m.bodies with
  | Instance { owner; _ } | Module_body { owner; _ } ->
      Symbol.Owner.segments owner
  | Of_file | Written_in _ -> []

let of_module m : Symbol.Application.argument =
  { identity = identity m; inside = inside m }
