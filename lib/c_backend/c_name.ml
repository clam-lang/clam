let replace_invalid_chars =
  String.map (function
    | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9') as c -> c
    | _ -> '_')

let pp_hash ppf text =
  Digest.string text |> Digest.to_hex |> String.take 8
  |> Format.pp_print_string ppf
