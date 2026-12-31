type place = { path : Path.t; start : Source.Offset.t }

type t =
  | Defined_at of place list
  | Declared_only of Semantic.Cursor.subject
      (** defined in a module type, or nowhere that a search found *)

type context = {
  definitions : Definition.context;
  module_types : (Path.t, Semantic.Module_type_bodies.t) Hashtbl.t;
      (** by file *)
  canonical : (Path.t, Path.t) Hashtbl.t;
      (** so that two checks that reach one file by two paths agree *)
}

let context doc =
  {
    definitions = Definition.context doc;
    module_types = Hashtbl.create 4;
    canonical = Hashtbl.create 4;
  }

let canonical context path =
  Remembered.find_or_add context.canonical path (fun () ->
      Fs.canonicalize_file_opt path |> Option.value ~default:path)

let module_types_of context (file : Driver.file) =
  Remembered.find_or_add context.module_types file.path (fun () ->
      Semantic.Module_type_bodies.of_file file)

let in_module_type context ({ span; written_in; _ } : Definition.target) =
  match written_in with
  | Clam file ->
      Semantic.Module_type_bodies.holds
        (module_types_of context file)
        span.start
  | C_header -> false

let of_subject context analysis subject =
  match
    Definition.of_subject Definition context.definitions analysis subject
  with
  | [] -> Declared_only subject
  | targets when List.exists (in_module_type context) targets ->
      Declared_only subject
  | targets ->
      Defined_at
        (List.map
           (fun ({ path; span; _ } : Definition.target) ->
             { path = canonical context path; start = span.start })
           targets)

let same_place a b =
  Path.equal a.path b.path && Source.Offset.equal a.start b.start

let same a b =
  match (a, b) with
  | Defined_at a, Defined_at b -> List.equal same_place a b
  | Declared_only a, Declared_only b -> Semantic.Cursor.same_subject a b
  | (Defined_at _ | Declared_only _), _ -> false

let is_declaration context (analysis : Driver.analysis)
    ({ span; subject } : Semantic.Cursor.t) =
  let is_here ({ path; span = place; _ } : Definition.target) =
    Path.equal path analysis.root.path
    && Source.Offset.equal place.start span.start
  in
  List.exists
    (fun goal ->
      Definition.of_subject goal context.definitions analysis subject
      |> List.exists is_here)
    [ Definition.Declaration; Definition ]
