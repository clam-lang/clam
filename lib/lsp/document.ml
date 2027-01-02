module Types = Linol.Lsp.Types

type files_read = Only of Path.Set.t | Any

type t = {
  uri : Types.DocumentUri.t;
  positions : Text_pos.t;
  analysis : (Driver.analysis, Driver.failure) result;
  files_read : files_read;
  client_files : Client_files.t;
  header_directories : C_compiler.header_directories;
  header_cache : C_headers.Cache.t;
  interface_store : Interface_artifact.Store.t;
}

let files_read_by = function
  | Error _ -> Any
  | Ok ({ files; headers_read; _ } : Driver.analysis) ->
      let clam = List.map (fun (file : Driver.file) -> file.path) files in
      Only
        (Path.Set.of_list
           (List.map Client_files.canonical (clam @ headers_read)))

let read_from_editor uri =
  match Path.extension (Client_files.path_of_uri uri) with
  | Some ("clm" | "clmi") -> true
  | Some _ | None -> false

let workspace_files client_files =
  List.map
    (fun ({ uri; text } : Client_files.open_file) : Semantic.Workspace.open_file
       -> { path = Client_files.path_of_uri uri; text })
    (Client_files.open_files client_files)

let analyse encoding ~header_directories ~header_cache ~interface_store
    ~client_files ({ uri; text } : Client_files.open_file) =
  let analysis =
    Semantic.Workspace.check ~header_directories ~header_cache ~interface_store
      ~open_files:(workspace_files client_files)
      (Client_files.path_of_uri uri)
  in
  {
    uri;
    positions = Text_pos.make encoding text;
    analysis;
    files_read = files_read_by analysis;
    client_files;
    header_directories;
    header_cache;
    interface_store;
  }

let path { uri; _ } = Client_files.path_of_uri uri

let workspace
    {
      uri;
      analysis;
      client_files;
      header_directories;
      header_cache;
      interface_store;
      _;
    } =
  Semantic.Workspace.make ~header_directories ~header_cache ~interface_store
    ~folders:(Client_files.folders client_files)
    ~analysed:[ (Client_files.path_of_uri uri, analysis) ]
    (workspace_files client_files)

let uri_of { client_files; _ } path = Client_files.uri_of client_files path
