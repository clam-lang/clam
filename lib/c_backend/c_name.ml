let replace_invalid_chars =
  String.map (function
    | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9') as c -> c
    | _ -> '_')

let pp_digest ppf digest =
  Digest.to_hex digest |> String.take 8 |> Format.pp_print_string ppf

let pp_hash ppf text = pp_digest ppf (Digest.string text)
