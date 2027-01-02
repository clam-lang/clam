type t = {
  instances : Instances.index Lazy.t;
  files : Driver.file list;
  modules : Driver.file list Symbol.Module_id.Map.t Lazy.t;
  beside : Instances.beside Lazy.t;
}

let files_of_modules files =
  List.fold_left
    (fun index (file : Driver.file) ->
      Symbol.Module_id.Map.update (Modules.id file.names)
        (fun known -> Some (file :: Option.value ~default:[] known))
        index)
    Symbol.Module_id.Map.empty files
  |> Symbol.Module_id.Map.map List.rev

let make (analysis : Driver.analysis) =
  let instances =
    lazy (Instances.in_files ~loaded:analysis.loaded analysis.files)
  in
  {
    instances;
    files = analysis.files;
    modules = lazy (files_of_modules analysis.files);
    beside =
      lazy (Instances.beside_interface ~loaded:analysis.loaded analysis.root);
  }

let instances t = Lazy.force t.instances

let declared t referent =
  t.files
  |> List.concat_map (fun (file : Driver.file) ->
      Named.places (Lazy.force file.named) referent
      |> List.filter_map (fun ({ span; written_in } : Named.place) ->
          match written_in with
          | In_function -> None
          | In_module | In_module_type -> Some (file, span)))

let files_of_module t module_id =
  Symbol.Module_id.Map.find_opt module_id (Lazy.force t.modules)
  |> Option.value ~default:[]

let beside_interface t = Lazy.force t.beside
