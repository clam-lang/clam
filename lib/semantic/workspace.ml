type open_file = { path : Path.t; text : string }

(* The module files of a workspace by their module, which is the canonical
   path of the file without its extension. *)
type by_module = {
  files : open_file list Path.Map.t;
  including : open_file list Path.Map.t;
      (** the files that include the module themselves *)
}

type t = {
  header_directories : C_compiler.header_directories;
  header_cache : C_headers.Cache.t;
  interface_store : Interface_artifact.Store.t;
  open_files : Driver.Open_files.t;
  module_files : open_file list Lazy.t;
  by_module : by_module Lazy.t;
  analyses : (Path.t, (Driver.analysis, Driver.failure) result) Hashtbl.t;
      (** by the canonical path of each file *)
  indexes : (Path.t, Check_index.t) Hashtbl.t;
      (** by the canonical path of the root of the check *)
  system_directories : Path.t list Lazy.t;
      (** the canonical paths of [header_directories] *)
  headers : (Path.t, string option) Hashtbl.t;
  canonical : (Path.t, Path.t) Hashtbl.t;
}

let include_paths = []

let options header_directories : Driver.options =
  {
    project_root = Path.here;
    include_paths;
    defines = [];
    header_directories;
    verify = false;
    constexpr_steps = Core_eval.default_steps;
    constexpr_depth = Core_eval.default_depth;
    line_directives = false;
  }

(* An exception is a mistake in the compiler. It is the failure of this file, so
   that the others are still checked. *)
let catching path f =
  match f () with
  | result -> result
  | exception ((Out_of_memory | Sys.Break) as stop) -> raise stop
  | exception bug ->
      let backtrace = Printexc.get_backtrace () in
      let reason = Printexc.to_string bug in
      Logs.err (fun m ->
          m "internal error while checking %a: %s@.%s" Path.pp path reason
            backtrace);
      Error (Format.asprintf "internal error: %s" reason)

let add_open files open_files =
  Driver.Open_files.add
    (List.map (fun { path; text } -> (path, text)) files)
    open_files

let check_with ~header_directories ~header_cache ~interface_store ~open_files
    path =
  catching path (fun () ->
      Driver.analyse ~header_cache ~interface_store
        (options header_directories)
        ~open_files path)

let check ~header_directories ~header_cache ~interface_store ~open_files path =
  check_with ~header_directories ~header_cache ~interface_store
    ~open_files:(add_open open_files Driver.Open_files.none)
    path

let canonical_in table path =
  Remembered.find_or_add table path (fun () ->
      Fs.canonicalize_file_opt path |> Option.value ~default:path)

let is_skipped directory =
  String.starts_with ~prefix:"." directory
  || String.starts_with ~prefix:"_" directory

let is_module path =
  match Path.extension path with
  | Some ("clm" | "clmi") -> true
  | Some _ | None -> false

(* The open modules, and those under [folders] that are not open, each once, by
   its canonical path. *)
let list_module_files ~canonical ~folders open_files =
  let opened =
    List.fold_left
      (fun files (file : open_file) ->
        if is_module file.path then
          Path.Map.add (canonical file.path) file files
        else files)
      Path.Map.empty open_files
  in
  let add_from_disk files path =
    match Fs.canonicalize_file_opt path with
    | Some canonical when not (Path.Map.mem canonical files) -> (
        match Fs.read canonical with
        | text -> Path.Map.add canonical { path = canonical; text } files
        | exception Sys_error _ -> files)
    | Some _ | None -> files
  in
  List.concat_map (Fs.files_under ~skip:is_skipped) folders
  |> List.filter is_module
  |> List.fold_left add_from_disk opened
  |> Path.Map.bindings
  |> List.map (fun (_, file) -> file)

let module_of_path ~canonical path = Path.without_extension (canonical path)

let add_to key value map =
  Path.Map.update key
    (fun values -> Some (value :: Option.value values ~default:[]))
    map

(* Each file of [module_files] by its module, and by each module that it
   includes. Each file is parsed once. *)
let index_by_module ~canonical ~open_files module_files =
  let open_paths =
    List.fold_left
      (fun paths ({ path; _ } : open_file) ->
        Path.Set.add (canonical path) paths)
      Path.Set.empty open_files
  in
  let exists path =
    Path.Set.mem (canonical path) open_paths || Fs.exists path
  in
  List.fold_left
    (fun { files; including } ({ path; text } as file) ->
      {
        files = add_to (module_of_path ~canonical path) file files;
        including =
          Driver.included_files ~include_paths ~exists path text
          |> List.fold_left
               (fun including included ->
                 add_to (module_of_path ~canonical included) file including)
               including;
      })
    { files = Path.Map.empty; including = Path.Map.empty }
    (List.rev module_files)

let make ~header_directories ~header_cache ~interface_store ~folders ~analysed
    open_files =
  let canonical = Hashtbl.create 4 in
  let module_files =
    lazy
      (list_module_files ~canonical:(canonical_in canonical) ~folders open_files)
  in
  {
    header_directories;
    header_cache;
    interface_store;
    open_files = add_open open_files Driver.Open_files.none;
    module_files;
    by_module =
      lazy
        (index_by_module ~canonical:(canonical_in canonical) ~open_files
           (Lazy.force module_files));
    analyses =
      List.to_seq analysed
      |> Seq.map (fun (path, analysis) ->
          (canonical_in canonical path, analysis))
      |> Hashtbl.of_seq;
    indexes = Hashtbl.create 4;
    system_directories =
      lazy
        (Lazy.force header_directories
        |> Result.value ~default:[]
        |> List.map (canonical_in canonical));
    headers = Hashtbl.create 4;
    canonical;
  }

let canonical t path = canonical_in t.canonical path

let analysis t path =
  Remembered.find_or_add t.analyses (canonical t path) (fun () ->
      check_with ~header_directories:t.header_directories
        ~header_cache:t.header_cache ~interface_store:t.interface_store
        ~open_files:t.open_files path)

let check_edited t edited paths =
  let open_files = add_open edited t.open_files in
  List.map
    (check_with ~header_directories:t.header_directories
       ~header_cache:t.header_cache ~interface_store:t.interface_store
       ~open_files)
    paths

let implementation t (interface : Driver.file) =
  analysis t (Path.with_extension "clm" interface.path) |> Result.to_option

let module_files t = Lazy.force t.module_files
let module_of t path = module_of_path ~canonical:(canonical t) path

let files_of_module t module_ =
  Path.Map.find_opt module_ (Lazy.force t.by_module).files
  |> Option.value ~default:[]

let including t module_ =
  Path.Map.find_opt module_ (Lazy.force t.by_module).including
  |> Option.value ~default:[]

let header_text t path =
  Remembered.find_or_add t.headers path (fun () ->
      match Fs.read path with
      | text -> Some text
      | exception Sys_error _ -> None)

let is_system_header t path =
  let path = canonical t path in
  List.exists
    (fun directory -> Option.is_some (Path.strip_prefix ~prefix:directory path))
    (Lazy.force t.system_directories)

let index t (analysis : Driver.analysis) =
  Remembered.find_or_add t.indexes (canonical t analysis.root.path) (fun () ->
      Check_index.make analysis)
