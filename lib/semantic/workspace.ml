type open_file = { path : Path.t; text : string }

type t = {
  header_cache : C_headers.Cache.t;
  folders : Path.t list;
  open_files : open_file list;
  analyses : (Path.t, (Driver.analysis, Driver.failure) result) Hashtbl.t;
      (** by the path that each file was checked at *)
  indexes : (Path.t, Check_index.t) Hashtbl.t;  (** by the root of the check *)
  headers : (Path.t, string option) Hashtbl.t;
  canonical : (Path.t, Path.t) Hashtbl.t;
}

let options : Driver.options =
  {
    project_root = Path.here;
    include_paths = [];
    defines = [];
    verify = false;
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

let check ~header_cache ~open_files path =
  let open_files = List.map (fun { path; text } -> (path, text)) open_files in
  catching path (fun () ->
      Driver.analyse ~header_cache options ~open_files path)

let make ~header_cache ~folders ~analysed open_files =
  {
    header_cache;
    folders;
    open_files;
    analyses = Hashtbl.of_seq (List.to_seq analysed);
    indexes = Hashtbl.create 4;
    headers = Hashtbl.create 4;
    canonical = Hashtbl.create 4;
  }

let analysis t path =
  Remembered.find_or_add t.analyses path (fun () ->
      check ~header_cache:t.header_cache ~open_files:t.open_files path)

let implementation t (interface : Driver.file) =
  analysis t (Path.with_extension "clm" interface.path) |> Result.to_option

let canonical t path =
  Remembered.find_or_add t.canonical path (fun () ->
      Fs.canonicalize_file_opt path |> Option.value ~default:path)

let is_skipped directory =
  String.starts_with ~prefix:"." directory
  || String.starts_with ~prefix:"_" directory

let is_module path =
  match Path.extension path with
  | Some ("clm" | "clmi") -> true
  | Some _ | None -> false

let module_files t =
  let opened =
    List.fold_left
      (fun files (file : open_file) ->
        if is_module file.path then
          Path.Map.add (canonical t file.path) file files
        else files)
      Path.Map.empty t.open_files
  in
  let add_from_disk files path =
    match Fs.canonicalize_file_opt path with
    | Some canonical when not (Path.Map.mem canonical files) -> (
        match Fs.read canonical with
        | text -> Path.Map.add canonical { path = canonical; text } files
        | exception Sys_error _ -> files)
    | Some _ | None -> files
  in
  List.concat_map (Fs.files_under ~skip:is_skipped) t.folders
  |> List.filter is_module
  |> List.fold_left add_from_disk opened
  |> Path.Map.bindings
  |> List.map (fun (_, file) -> file)

let header_text t path =
  Remembered.find_or_add t.headers path (fun () ->
      match Fs.read path with
      | text -> Some text
      | exception Sys_error _ -> None)

let index t (analysis : Driver.analysis) =
  Remembered.find_or_add t.indexes analysis.root.path (fun () ->
      Check_index.make analysis)
