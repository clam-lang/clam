module Types = Linol.Lsp.Types

type open_file = { uri : Types.DocumentUri.t; text : string }
type files_read = Only of Path.Set.t | Any

type t = {
  uri : Types.DocumentUri.t;
  positions : Text_pos.t;
  analysis : (Driver.analysis, Driver.failure) result;
  files_read : files_read;
  open_files : open_file list;
  header_cache : C_headers.Cache.t;
}

let options : Driver.options =
  {
    project_root = Path.here;
    include_paths = [];
    defines = [];
    verify = false;
    line_directives = false;
  }

let path_of uri = Path.of_string (Types.DocumentUri.to_path uri)
let canonical path = Fs.canonicalize_file_opt path |> Option.value ~default:path
let canonical_path uri = canonical (path_of uri)

let files_read_by = function
  | Error _ -> Any
  | Ok ({ files; headers_read; _ } : Driver.analysis) ->
      let clam = List.map (fun (file : Driver.file) -> file.path) files in
      Only (Path.Set.of_list (List.map canonical (clam @ headers_read)))

let read_from_editor uri =
  match Path.extension (path_of uri) with
  | Some ("clm" | "clmi") -> true
  | Some _ | None -> false

let check ~header_cache ~open_files path =
  let open_files =
    List.map (fun { uri; text } -> (path_of uri, text)) open_files
  in
  Driver.analyse ~header_cache options ~open_files path

(* An exception is a mistake in the compiler. It is the failure of this file, so
   that the others are still checked. *)
let catching uri f =
  match f () with
  | result -> result
  | exception ((Out_of_memory | Sys.Break) as stop) -> raise stop
  | exception bug ->
      let backtrace = Printexc.get_backtrace () in
      let reason = Printexc.to_string bug in
      Logs.err (fun m ->
          m "internal error while checking %s: %s@.%s"
            (Types.DocumentUri.to_string uri)
            reason backtrace);
      Error (Format.asprintf "internal error: %s" reason)

let analyse encoding ~header_cache ~open_files { uri; text } =
  let analysis =
    catching uri (fun () -> check ~header_cache ~open_files (path_of uri))
  in
  {
    uri;
    positions = Text_pos.make encoding text;
    analysis;
    files_read = files_read_by analysis;
    open_files;
    header_cache;
  }

let implementation { open_files; header_cache; _ } (interface : Driver.file) =
  Path.with_extension "clm" interface.path
  |> check ~header_cache ~open_files
  |> Result.to_option

let uri_of { open_files; _ } path =
  let path = canonical path in
  let is_at_path (file : open_file) =
    Path.equal (canonical (path_of file.uri)) path
  in
  match List.find_opt is_at_path open_files with
  | Some file -> file.uri
  | None -> Types.DocumentUri.of_path (Path.to_string path)
