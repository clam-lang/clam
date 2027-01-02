type mark = Warning of string | Error of string
type t = mark String.Map.t

(* How the two attributes start and end, and what the text between is. *)
let forms =
  [
    ({|warning("|}, {|")))|}, fun text -> Warning text);
    ({|error("|}, {|")))|}, fun text -> Error text);
    ({|gnu::warning("|}, {|")]]|}, fun text -> Warning text);
    ({|gnu::error("|}, {|")]]|}, fun text -> Error text);
  ]

let mark_of attribute =
  List.find_map
    (fun (after, before, mark) ->
      Header_attributes.text attribute ~after ~before |> Option.map mark)
    forms

let mark_in head = Header_attributes.in_head head |> List.find_map mark_of

let create declarations =
  declarations
  |> List.filter (fun declaration -> Clang.kind declaration = Function)
  |> List.fold ~init:String.Map.empty (fun marks function_ ->
      match mark_in (Clang.head function_) with
      | Some mark -> String.Map.add (Clang.name function_) mark marks
      | None -> marks)

let find name t = String.Map.find_opt name t
