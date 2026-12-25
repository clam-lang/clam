let part =
  String.map (function
    | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9') as c -> c
    | _ -> '_')
