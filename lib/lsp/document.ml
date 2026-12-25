module Types = Linol.Lsp.Types

type t = {
  uri : Types.DocumentUri.t;
  positions : Text_pos.t;
  analysis : (Driver.analysis, Driver.failure) result;
}

let options : Driver.options = { include_paths = []; defines = [] }

let analyse encoding ~open_files uri text =
  let path = Path.of_string (Types.DocumentUri.to_path uri) in
  {
    uri;
    positions = Text_pos.make encoding text;
    analysis = Driver.analyse options ~open_files path;
  }
