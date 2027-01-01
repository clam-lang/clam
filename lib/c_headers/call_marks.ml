type mark = Warning of string | Error of string
type t = mark String.Map.t

(* The attributes of a declaration, without the brackets around each and with
   what comes before the next one:

     __attribute__((cold)) __attribute__((warning("no"))) int f(int n)

     cold)) |  warning("no"))) int f(int n)

   Clang does not escape a quote in a text, so a text can have what looks like an
   attribute in it:

     __attribute__((deprecated("was __attribute__((cold)) before")))

   An attribute has to be closed before the next one can start, so a start that
   comes earlier is a part of a text. A text with both an end and a start in it,
   in this order, can't be told from two attributes and is read as those. *)
let attributes written =
  let next_start ~from =
    [ ("__attribute__((", "))"); ("[[", "]]") ]
    |> List.filter_map (fun (opening, closing) ->
        String.find ~from opening written
        |> Option.map (fun at -> (at, at + String.length opening, closing)))
    |> List.fold ~init:None (fun first ((at, _, _) as start) ->
        match first with
        | Some (first_at, _, _) when first_at < at -> first
        | Some _ | None -> Some start)
  in
  (* Goes on with the attribute that starts at [inside], which is not closed
     before [from]. *)
  let rec from_attribute ~inside ~closing ~from =
    let next = next_start ~from in
    let stop =
      match next with Some (at, _, _) -> at | None -> String.length written
    in
    let is_closed =
      String.find ~from closing written
      |> Option.exists (fun closed_at -> closed_at < stop)
    in
    match next with
    | Some (_, inside_next, _) when not is_closed ->
        from_attribute ~inside ~closing ~from:inside_next
    | Some (_, inside_next, closing_next) ->
        String.slice ~start:inside ~stop written
        :: from_attribute ~inside:inside_next ~closing:closing_next
             ~from:inside_next
    | None -> [ String.slice ~start:inside ~stop written ]
  in
  match next_start ~from:0 with
  | Some (_, inside, closing) -> from_attribute ~inside ~closing ~from:inside
  | None -> []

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

let mark_in written = attributes written |> List.find_map mark_of

let create declarations =
  declarations
  |> List.filter (fun declaration -> Clang.kind declaration = Function)
  |> List.fold ~init:String.Map.empty (fun marks function_ ->
      match mark_in (Clang.head function_) with
      | Some mark -> String.Map.add (Clang.name function_) mark marks
      | None -> marks)

let find name t = String.Map.find_opt name t
