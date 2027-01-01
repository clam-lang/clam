let warnings_of (headers : C_include.entity list) =
  List.filter_map
    (fun ({ use; call_warning; _ } : C_include.entity) ->
      match (use, call_warning) with
      | Value name, Some text -> Some (name, text)
      | Value _, None | Type _, _ -> None)
    headers
  |> String.Map.of_list

let rec in_statement warnings file ({ kind; span } : Core.stmt) =
  let inside = List.concat_map (in_statement warnings file) in
  match kind with
  | Call
      {
        callee = Constant (Function { global = Header_function name; _ });
        args = _;
        result = _;
      } ->
      String.Map.find_opt name warnings
      |> Option.map (fun text -> ({ Source_map.file; span }, text))
      |> Option.to_list
  | If { then_; else_; condition = _ } -> inside then_ @ inside else_
  | Loop { body; label = _ } | Labeled (_, body) | Block body -> inside body
  | Call _ | Declare _ | Assign _ | Read_volatile _ | Write_volatile _ | Break _
  | Switch _ | Fail _ | Return _ ->
      []

let find ({ headers; functions; _ } : Core.t) =
  let warnings = warnings_of headers in
  if String.Map.is_empty warnings then []
  else
    List.concat_map
      (fun ({ body; file; _ } : Core.fn) ->
        List.concat_map (in_statement warnings file) body)
      functions
