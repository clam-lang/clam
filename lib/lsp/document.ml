module Types = Linol.Lsp.Types

type open_file = { uri : Types.DocumentUri.t; text : string }

type t = {
  uri : Types.DocumentUri.t;
  positions : Text_pos.t;
  analysis : (Driver.analysis, Driver.failure) result;
  open_files : open_file list;
}

let options : Driver.options =
  { include_paths = []; defines = []; verify = false }

let path_of uri = Path.of_string (Types.DocumentUri.to_path uri)

let check ~open_files path =
  let open_files =
    List.map (fun { uri; text } -> (path_of uri, text)) open_files
  in
  Driver.analyse options ~open_files path

let analyse encoding ~open_files { uri; text } =
  {
    uri;
    positions = Text_pos.make encoding text;
    analysis = check ~open_files (path_of uri);
    open_files;
  }

let implementation { open_files; _ } (interface : Driver.file) =
  Path.with_extension "clm" interface.path
  |> check ~open_files |> Result.to_option
  |> Option.map (fun (analysis : Driver.analysis) -> analysis.root)

let uri_of { open_files; _ } path =
  let canonical path =
    Fs.canonicalize_file_opt path |> Option.value ~default:path
  in
  let path = canonical path in
  let is_at_path (file : open_file) =
    Path.equal (canonical (path_of file.uri)) path
  in
  match List.find_opt is_at_path open_files with
  | Some file -> file.uri
  | None -> Types.DocumentUri.of_path (Path.to_string path)
