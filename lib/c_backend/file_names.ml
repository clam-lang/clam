type t = string Path.Map.t

let of_functions functions =
  functions
  |> List.fold ~init:Path.Map.empty (fun names ({ file; _ } : Core.fn) ->
      if Path.Map.mem file names then names
      else
        let name =
          match Path.Map.cardinal names with
          | 0 -> "clam_file"
          | others -> Format.asprintf "clam_file_%d" (others + 1)
        in
        Path.Map.add file name names)

let find = Path.Map.find
let bindings = Path.Map.bindings
