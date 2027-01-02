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

let rec last_start ?found ~from part text =
  match String.find ~from part text with
  | Some at -> last_start ~found:at ~from:(at + 1) part text
  | None -> found

(* The text ends with the last end that there is, as it can have one in it. *)
let mark_of attribute =
  List.find_map
    (fun (prefix, ending, mark) ->
      if String.starts_with ~prefix attribute then
        let start = String.length prefix in
        last_start ~from:start ending attribute
        |> Option.map (fun stop -> String.slice ~start ~stop attribute |> mark)
      else None)
    forms

let mark_in head = Attributes.in_head head |> List.find_map mark_of

let create declarations =
  declarations
  |> List.filter (fun declaration -> Clang.kind declaration = Function)
  |> List.fold ~init:String.Map.empty (fun marks function_ ->
      match mark_in (Clang.head function_) with
      | Some mark -> String.Map.add (Clang.name function_) mark marks
      | None -> marks)

let find name t = String.Map.find_opt name t
