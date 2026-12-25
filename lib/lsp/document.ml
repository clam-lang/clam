module Types = Linol.Lsp.Types

type t = {
  uri : Types.DocumentUri.t;
  positions : Text_pos.t;
  analysis : (Driver.analysis, Driver.failure) result;
  open_files : (Path.t * string) list;
}

let options : Driver.options =
  { include_paths = []; defines = []; verify = false }

let analyse encoding ~open_files uri text =
  let path = Path.of_string (Types.DocumentUri.to_path uri) in
  {
    uri;
    positions = Text_pos.make encoding text;
    analysis = Driver.analyse options ~open_files path;
    open_files;
  }

let implementation { open_files; _ } (interface : Driver.file) =
  Path.with_extension "clm" interface.path
  |> Driver.analyse options ~open_files
  |> Result.to_option
  |> Option.map (fun (analysis : Driver.analysis) -> analysis.root)
