open Marks

type role = Defines | Declares | Uses
type moniker = Global of point list | Local of int

type occurrence = {
  span : Source.Span.t;
  role : role;
  moniker : moniker;
  defined_by : point list option;
}

(* What makes two names one thing: the places of a global, or the number of a
   local in its file. *)
type key = Global_at of point list | Local_in of Path.t * int

let compare_key a b =
  match (a, b) with
  | Global_at a, Global_at b -> List.compare compare_point a b
  | Local_in (path, n), Local_in (path', n') -> (
      match Path.compare path path' with
      | 0 -> Int.compare n n'
      | order -> order)
  | Global_at _, Local_in _ -> -1
  | Local_in _, Global_at _ -> 1

module Key_map = Map.Make (struct
  type t = key

  let compare = compare_key
end)

module Int_map = Map.Make (Int)

let key_of path = function
  | Global points -> Global_at (List.sort compare_point points)
  | Local number -> Local_in (path, number)

(* A name of the answers, with the file that it is in. *)
type found = { place : place; occurrence : occurrence }

(* The names of one thing, in the order of the files and of the text. *)
type thing = { names : found list }

let things occurrences =
  let founds =
    List.concat_map
      (fun (path, occurrences) ->
        List.map
          (fun occurrence ->
            { place = { path; span = occurrence.span }; occurrence })
          occurrences)
      occurrences
  in
  let order, names =
    List.fold_left
      (fun (order, names) found ->
        let key = key_of found.place.path found.occurrence.moniker in
        match Key_map.find_opt key names with
        | Some earlier -> (order, Key_map.add key (found :: earlier) names)
        | None -> (key :: order, Key_map.add key [ found ] names))
      ([], Key_map.empty) founds
  in
  List.rev_map (fun key -> { names = List.rev (Key_map.find key names) }) order

(* {1 Tags} *)

(* The tag of each thing: the one that the fixture writes at most of its names,
   unless a thing with more names of that tag has it. A thing with no tag of
   its own gets the word of its first name, or that word and [.2], [.3], and so
   on, as [Name_checks] numbers them. *)
let name_things (fixture : Fixture.t) written things =
  let written_tags { names; _ } =
    List.fold_left
      (fun counts { place; _ } ->
        match Place_map.find_opt place written with
        | Some { tags; _ } ->
            String.Set.fold
              (fun tag counts ->
                String.Map.update tag
                  (fun count -> Some (1 + Option.value count ~default:0))
                  counts)
              tags counts
        | None -> counts)
      String.Map.empty names
  in
  let claims =
    List.concat
      (List.mapi
         (fun index thing ->
           String.Map.bindings (written_tags thing)
           |> List.map (fun (tag, count) -> (count, index, tag)))
         things)
    |> List.sort (fun (count, index, tag) (count', index', tag') ->
        match Int.compare count' count with
        | 0 -> (
            match Int.compare index index' with
            | 0 -> String.compare tag tag'
            | order -> order)
        | order -> order)
  in
  let named, taken =
    List.fold_left
      (fun (named, taken) (_, index, tag) ->
        if Int_map.mem index named || String.Set.mem tag taken then
          (named, taken)
        else (Int_map.add index tag named, String.Set.add tag taken))
      (Int_map.empty, String.Set.empty)
      claims
  in
  let word_of { names; _ } =
    match names with
    | { place = { path; span }; _ } :: _ ->
        let file =
          List.find
            (fun (file : Fixture.file) -> Path.equal file.path path)
            fixture.files
        in
        Source.Span.text file.text span
    | [] -> invalid_arg "a thing with no names"
  in
  let rec fresh word n taken =
    let tag = if n = 1 then word else Format.asprintf "%s.%d" word n in
    if String.Set.mem tag taken then fresh word (n + 1) taken else tag
  in
  let _, tags =
    List.fold_left
      (fun (taken, tags) (index, thing) ->
        match Int_map.find_opt index named with
        | Some tag -> (taken, tag :: tags)
        | None ->
            let tag = fresh (word_of thing) 1 taken in
            (String.Set.add tag taken, tag :: tags))
      (taken, [])
      (List.mapi (fun index thing -> (index, thing)) things)
  in
  List.combine (List.rev tags) things

(* {1 The fixture as the answers have it} *)

let add place label labels =
  Place_map.update place
    (fun found ->
      Some (merge_labels label (Option.value found ~default:no_label)))
    labels

let own_words tag { occurrence; _ } ~first =
  let targets =
    match occurrence.role with
    | Defines -> Targets.singleton { goal = Definition; of_tag = tag }
    | Declares -> Targets.singleton { goal = Declaration; of_tag = tag }
    | Uses -> Targets.empty
  in
  let local =
    match occurrence.moniker with Local _ -> first | Global _ -> false
  in
  { tags = String.Set.singleton tag; targets; local }

(* The labels that the answers give: each name with its tag and its role, and
   [def:TAG] at each place of a moniker that no name of TAG defines, and at
   each place of a [defined_by]. [starts] has each name by where it starts, so
   that a place at the start of a name is that name. *)
let labels_of_answers (fixture : Fixture.t) named =
  let in_fixture path =
    List.exists
      (fun (file : Fixture.file) -> Path.equal file.path path)
      fixture.files
  in
  let starts =
    List.fold_left
      (fun starts (_, { names; _ }) ->
        List.fold_left
          (fun starts { place; _ } ->
            Point_map.add
              { path = place.path; offset = place.span.start }
              place starts)
          starts names)
      Point_map.empty named
  in
  let place_at (point : point) =
    if not (in_fixture point.path) then
      invalid_arg
        (Format.asprintf "a place in %a, which is not in the fixture" Path.pp
           point.path);
    match Point_map.find_opt point starts with
    | Some place -> place
    | None ->
        { path = point.path; span = Source.Span.make point.offset point.offset }
  in
  let defines tag points labels =
    List.fold_left
      (fun labels point ->
        add (place_at point)
          {
            no_label with
            targets = Targets.singleton { goal = Definition; of_tag = tag };
          }
          labels)
      labels points
  in
  let defining names =
    List.filter_map
      (fun { place; occurrence } ->
        match occurrence.role with
        | Defines -> Some ({ path = place.path; offset = place.span.start }, ())
        | Declares | Uses -> None)
      names
    |> Point_map.of_list
  in
  List.fold_left
    (fun labels (tag, { names; _ }) ->
      let labels, _ =
        List.fold_left
          (fun (labels, first) found ->
            (add found.place (own_words tag found ~first) labels, false))
          (labels, true) names
      in
      let places_of_moniker =
        match names with
        | { occurrence = { moniker = Global points; _ }; _ } :: _ ->
            let defining = defining names in
            List.filter (fun point -> not (Point_map.mem point defining)) points
        | { occurrence = { moniker = Local _; _ }; _ } :: _ | [] -> []
      in
      let places_of_definition =
        match names with
        | { occurrence = { defined_by = Some []; _ }; _ } :: _ ->
            invalid_arg (Format.asprintf "`%s` is defined by no place" tag)
        | { occurrence = { defined_by = Some points; _ }; _ } :: _ -> points
        | { occurrence = { defined_by = None; _ }; _ } :: _ | [] -> []
      in
      defines tag (places_of_moniker @ places_of_definition) labels)
    Place_map.empty named

(* {1 The check} *)

(* [written] without a [decl:TAG], which says nothing of the names of a file:
   a name declares only its own tag. *)
let reject_declarations written =
  Place_map.iter
    (fun (place : place) { tags; targets; _ } ->
      Targets.iter
        (fun { goal; of_tag } ->
          match goal with
          | Declaration when not (String.Set.mem of_tag tags) ->
              invalid_arg
                (Format.asprintf "%a: `decl:%s` says nothing of occurrences"
                   Path.pp place.path of_tag)
          | Declaration | Definition -> ())
        targets)
    written

let print_summaries fixture summary named =
  Marks.print_summaries fixture
    (List.concat_map
       (fun (tag, { names; _ }) ->
         List.map
           (fun { place; _ } ->
             ( tag,
               { path = place.path; offset = place.span.start },
               summary place ))
           names)
       named)

let check ?summary fixture ~diagnostics occurrences =
  let written, written_diagnostics = Marks.labels fixture in
  reject_declarations written;
  let named = name_things fixture written (things occurrences) in
  Option.iter (fun summary -> print_summaries fixture summary named) summary;
  let answered = labels_of_answers fixture named in
  if not (Marks.same_labels written written_diagnostics answered diagnostics)
  then Marks.fail_with_answers fixture answered diagnostics
