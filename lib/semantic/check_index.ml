type t = {
  instances : Instances.index Lazy.t;
  module_types : Module_types.index Lazy.t;
  files : Driver.file list;
  modules : Driver.file list Symbol.Module_id.Map.t Lazy.t;
  functors : Functors.t list Symbol.Application.Functor_map.t Lazy.t;
  beside : Instances.beside Lazy.t;
  module_type_bodies : (Path.t, Module_type_bodies.t) Hashtbl.t;
      (** of each file *)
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
  let instances = lazy (Instances.in_files analysis.files) in
  {
    instances;
    module_types =
      lazy (Module_types.index analysis.files (Lazy.force instances));
    files = analysis.files;
    modules = lazy (files_of_modules analysis.files);
    functors = lazy (Functors.in_files analysis.files);
    beside = lazy (Instances.beside_interface analysis.root);
    module_type_bodies = Hashtbl.create 4;
  }

let instances t = Lazy.force t.instances
let module_types t = Lazy.force t.module_types

let declared t symbol =
  t.files
  |> List.concat_map (fun (file : Driver.file) ->
      Named.places (Lazy.force file.named) (Symbol symbol)
      |> List.filter_map (fun ({ span; written_in } : Named.place) ->
          match written_in with
          | In_function -> None
          | In_module | In_module_type -> Some (file, span)))

let files_of_module t module_id =
  Symbol.Module_id.Map.find_opt module_id (Lazy.force t.modules)
  |> Option.value ~default:[]

let written_functors t functor_ =
  Symbol.Application.Functor_map.find_opt functor_ (Lazy.force t.functors)
  |> Option.value ~default:[]

let beside_interface t = Lazy.force t.beside

let in_module_type t (file : Driver.file) offset =
  Module_type_bodies.holds
    (Remembered.find_or_add t.module_type_bodies file.path (fun () ->
         Module_type_bodies.of_file file))
    offset
