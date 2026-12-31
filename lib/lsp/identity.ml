type place = { path : Path.t; start : int }

type t =
  | Defined_at of place list
  | Declared_only of Cursor.subject
      (** defined in a module type, or nowhere that a search found *)

type context = {
  definitions : Definition.context;
  module_types : (Path.t, Module_type_bodies.t) Hashtbl.t;  (** by file *)
}

let context doc =
  { definitions = Definition.context doc; module_types = Hashtbl.create 4 }

let module_types_of context (file : Driver.file) =
  match Hashtbl.find_opt context.module_types file.path with
  | Some bodies -> bodies
  | None ->
      let bodies = Module_type_bodies.of_file file in
      Hashtbl.replace context.module_types file.path bodies;
      bodies

let in_module_type context ({ span; written_in; _ } : Definition.target) =
  match written_in with
  | Clam file ->
      Module_type_bodies.holds (module_types_of context file) span.start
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
             { path; start = span.start })
           targets)

let same_place a b = Path.equal a.path b.path && a.start = b.start

let same a b =
  match (a, b) with
  | Defined_at a, Defined_at b -> List.equal same_place a b
  | Declared_only a, Declared_only b -> Cursor.same_subject a b
  | (Defined_at _ | Declared_only _), _ -> false
