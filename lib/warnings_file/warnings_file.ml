let separator = '\x1e'

let write path warnings =
  List.map (fun text -> Format.asprintf "%s%c" text separator) warnings
  |> String.concat "" |> Fs.write_if_changed path

let read path =
  Fs.read path
  |> String.split_on_char separator
  |> List.filter (fun text -> not (String.equal text ""))

let read_all paths =
  let add (seen, warnings) text =
    if String.Set.mem text seen then (seen, warnings)
    else (String.Set.add text seen, text :: warnings)
  in
  let _, warnings =
    List.concat_map read paths |> List.fold ~init:(String.Set.empty, []) add
  in
  List.rev warnings
