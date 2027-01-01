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
  interface_store : Interface_artifact.Store.t;
}

let path_of_uri uri = Path.of_string (Types.DocumentUri.to_path uri)
let canonical path = Fs.canonicalize_file_opt path |> Option.value ~default:path
let canonical_path uri = canonical (path_of_uri uri)

let files_read_by = function
  | Error _ -> Any
  | Ok ({ files; headers_read; _ } : Driver.analysis) ->
      let clam = List.map (fun (file : Driver.file) -> file.path) files in
      Only (Path.Set.of_list (List.map canonical (clam @ headers_read)))

let read_from_editor uri =
  match Path.extension (path_of_uri uri) with
  | Some ("clm" | "clmi") -> true
  | Some _ | None -> false

let workspace_files open_files =
  List.map
    (fun { uri; text } : Semantic.Workspace.open_file ->
      { path = path_of_uri uri; text })
    open_files

let analyse encoding ~header_cache ~interface_store ~open_files { uri; text } =
  let analysis =
    Semantic.Workspace.check ~header_cache ~interface_store
      ~open_files:(workspace_files open_files)
      (path_of_uri uri)
  in
  {
    uri;
    positions = Text_pos.make encoding text;
    analysis;
    files_read = files_read_by analysis;
    open_files;
    header_cache;
    interface_store;
  }

let path { uri; _ } = path_of_uri uri

let workspace ~folders
    { uri; analysis; open_files; header_cache; interface_store; _ } =
  Semantic.Workspace.make ~header_cache ~interface_store ~folders
    ~analysed:[ (path_of_uri uri, analysis) ]
    (workspace_files open_files)

let uri_of { open_files; _ } path =
  let path = canonical path in
  let is_at_path (file : open_file) =
    Path.equal (canonical (path_of_uri file.uri)) path
  in
  match List.find_opt is_at_path open_files with
  | Some file -> file.uri
  | None -> Types.DocumentUri.of_path (Path.to_string path)
