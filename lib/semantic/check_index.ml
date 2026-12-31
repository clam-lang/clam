type t = {
  instances : Instances.index Lazy.t;
  module_types : Module_types.index Lazy.t;
  symbols : (Driver.file * Source.Span.t) list Symbol.Map.t Lazy.t;
  modules : Driver.file list Symbol.Module_id.Map.t Lazy.t;
  functors : Functors.t list Symbol.Application.Functor_map.t Lazy.t;
  in_functions : Source.Offset.t Symbol.Map.t Lazy.t;
  local_types : Ty.t Symbol.Map.t Lazy.t;
  beside : Instances.beside Lazy.t;
  tokens : (Path.t, Cst.Node.token Source.Offset.Map.t) Hashtbl.t;
      (** of each file, by where they start *)
  module_type_bodies : (Path.t, Module_type_bodies.t) Hashtbl.t;
      (** of each file *)
}

let declared_symbols files =
  let add file index (symbol, (name : Token.t)) =
    Symbol.Map.update symbol
      (fun known -> Some ((file, name.span) :: Option.value ~default:[] known))
      index
  in
  List.fold_left
    (fun index file ->
      List.fold_left (add file) index (Declarations.in_file file))
    Symbol.Map.empty files
  |> Symbol.Map.map List.rev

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
    symbols = lazy (declared_symbols analysis.files);
    modules = lazy (files_of_modules analysis.files);
    functors = lazy (Functors.in_files analysis.files);
    in_functions = lazy (Resolve.definition_starts analysis.uses);
    local_types = lazy (Locals.types analysis.functions);
    beside = lazy (Instances.beside_interface analysis.root);
    tokens = Hashtbl.create 4;
    module_type_bodies = Hashtbl.create 4;
  }

let instances t = Lazy.force t.instances
let module_types t = Lazy.force t.module_types

let declared t symbol =
  Symbol.Map.find_opt symbol (Lazy.force t.symbols) |> Option.value ~default:[]

let files_of_module t module_id =
  Symbol.Module_id.Map.find_opt module_id (Lazy.force t.modules)
  |> Option.value ~default:[]

let written_functors t functor_ =
  Symbol.Application.Functor_map.find_opt functor_ (Lazy.force t.functors)
  |> Option.value ~default:[]

let declared_in_function t symbol =
  Symbol.Map.find_opt symbol (Lazy.force t.in_functions)

let tokens_by_start t (file : Driver.file) =
  Remembered.find_or_add t.tokens file.path (fun () ->
      Cst.Node.tokens (Ast.syntax file.tree)
      |> List.fold_left
           (fun index (at : Cst.Node.token) ->
             Source.Offset.Map.add at.token.span.start at index)
           Source.Offset.Map.empty)

let token_starting_at t file offset =
  Source.Offset.Map.find_opt offset (tokens_by_start t file)

let beside_interface t = Lazy.force t.beside

let in_module_type t (file : Driver.file) offset =
  Module_type_bodies.holds
    (Remembered.find_or_add t.module_type_bodies file.path (fun () ->
         Module_type_bodies.of_file file))
    offset

let local_type t symbol = Symbol.Map.find_opt symbol (Lazy.force t.local_types)
