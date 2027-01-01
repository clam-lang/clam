type goal = Declaration | Definition
type place = { path : Path.t; span : Source.Span.t }
type question = { path : Path.t; offset : Source.Offset.t }

type diagnostic = {
  place : place;
  severity : Source.Diagnostic.severity;
  message : string;
}

type query =
  | Targets of goal * (question -> place list)
  | Highlights of (question -> place list)
  | References of {
      including_declarations : question -> place list;
      excluding_declarations : question -> place list;
    }
  | Summaries of (question -> string option)

let compare_place (a : place) (b : place) =
  match Path.compare a.path b.path with
  | 0 -> (
      match Source.Offset.compare a.span.start b.span.start with
      | 0 -> Source.Offset.compare a.span.stop b.span.stop
      | order -> order)
  | order -> order

let equal_place a b = compare_place a b = 0

module Place_map = Map.Make (struct
  type t = place

  let compare = compare_place
end)

(* [def:TAG] says that a place is the definition of the names of TAG. *)
type target = { goal : goal; of_tag : string }

let compare_target a b =
  match (a.goal, b.goal) with
  | Declaration, Definition -> -1
  | Definition, Declaration -> 1
  | Declaration, Declaration | Definition, Definition ->
      String.compare a.of_tag b.of_tag

module Targets = Set.Make (struct
  type t = target

  let compare = compare_target
end)

(* What the label of a name says, or of a place that is no name, whose [tags]
   are empty. A fixture gives a place one tag at most, and the answers can give
   it more. *)
type name_label = { tags : String.Set.t; targets : Targets.t }

let no_label = { tags = String.Set.empty; targets = Targets.empty }

type label =
  | Name of name_label
  | Diagnostic of Source.Diagnostic.severity * string

(* {1 Labels as text} *)

let target_of_word word ~own =
  match String.split_on_char ':' word with
  | [ "decl" ] -> Some (own Declaration)
  | [ "def" ] -> Some (own Definition)
  | [ "decl"; of_tag ] -> Some { goal = Declaration; of_tag }
  | [ "def"; of_tag ] -> Some { goal = Definition; of_tag }
  | _ -> None

let name_label_of_words path words =
  let fail format =
    Format.kasprintf invalid_arg ("%a: " ^^ format) Path.pp path
  in
  let is_target word =
    Option.is_some
      (target_of_word word ~own:(fun goal -> { goal; of_tag = "" }))
  in
  let tag, words =
    match words with
    | first :: rest when not (is_target first) -> (Some first, rest)
    | [] | _ :: _ -> (None, words)
  in
  let own goal =
    match tag with
    | Some of_tag -> { goal; of_tag }
    | None -> fail "`decl` or `def` with no tag before it"
  in
  let target word =
    match target_of_word word ~own with
    | Some target -> target
    | None -> fail "`%s` is not a word of a label" word
  in
  {
    tags = Option.fold ~none:String.Set.empty ~some:String.Set.singleton tag;
    targets = Targets.of_list (List.map target words);
  }

let label_of_mark ({ path; label; _ } : Fixture.mark) =
  let message_after word =
    String.trim (String.drop (String.length word) (String.trim label))
  in
  match String.split_on_char ' ' label |> List.filter (( <> ) "") with
  | "error:" :: _ -> Diagnostic (Error, message_after "error:")
  | "warning:" :: _ -> Diagnostic (Warning, message_after "warning:")
  | words -> Name (name_label_of_words path words)

let text_of_label { tags; targets } =
  let own =
    match String.Set.elements tags with
    | [ tag ] -> Some tag
    | [] | _ :: _ :: _ -> None
  in
  let is_own { of_tag; _ } =
    Option.fold ~none:false ~some:(String.equal of_tag) own
  in
  let word ({ goal; of_tag } as target) =
    let goal_word =
      match goal with Declaration -> "decl" | Definition -> "def"
    in
    if is_own target then goal_word else goal_word ^ ":" ^ of_tag
  in
  let owned, others = List.partition is_own (Targets.elements targets) in
  let tag_words =
    match String.Set.elements tags with
    | [] -> []
    | tags -> [ String.concat "/" tags ]
  in
  String.concat " " (tag_words @ List.map word (owned @ others))

let text_of_diagnostic { severity; message; _ } =
  let severity =
    match severity with
    | Source.Diagnostic.Error -> "error"
    | Warning -> "warning"
  in
  severity ^ ": " ^ String.concat " | " (String.split_on_char '\n' message)

let compare_diagnostic a b =
  match compare_place a.place b.place with
  | 0 -> String.compare (text_of_diagnostic a) (text_of_diagnostic b)
  | order -> order

(* {1 Questions and answers} *)

(* A question of the fixture: a name with a tag in a file that is open, at
   [at]. *)
type asked = { question : question; tag : string; at : place }

(* A question, with what each query gave it, in the order of the queries: the
   places of each answer, in order. [Summaries] gives none. *)
type answered = { asked : asked; answers : place list list list }

let answers query question =
  let sorted places = List.sort compare_place places in
  match query with
  | Targets (_, answer) | Highlights answer -> [ sorted (answer question) ]
  | References { including_declarations; excluding_declarations } ->
      [
        sorted (including_declarations question);
        sorted (excluding_declarations question);
      ]
  | Summaries _ -> []

let equal_answers = List.equal (List.equal (List.equal equal_place))

let is_name (place : place) =
  not (Source.Offset.equal place.span.start place.span.stop)

module Place_set = Set.Make (struct
  type t = place

  let compare = compare_place
end)

module Target_map = Map.Make (struct
  type t = target

  let compare = compare_target
end)

(* What the labels of a fixture say, found once: the names of each tag, and
   the places that each target is at. *)
type said = {
  names_of_tag : Place_set.t String.Map.t;
  at_target : Place_set.t Target_map.t;
}

let said_by names =
  let add_place place = function
    | Some places -> Some (Place_set.add place places)
    | None -> Some (Place_set.singleton place)
  in
  List.fold_left
    (fun { names_of_tag; at_target } (place, { tags; targets }) ->
      {
        names_of_tag =
          (if is_name place then
             String.Set.fold
               (fun tag map -> String.Map.update tag (add_place place) map)
               tags names_of_tag
           else names_of_tag);
        at_target =
          Targets.fold
            (fun target map -> Target_map.update target (add_place place) map)
            targets at_target;
      })
    { names_of_tag = String.Map.empty; at_target = Target_map.empty }
    names

(* The places that the labels give [query] at [asked], as [answers] has them. *)
let expected { names_of_tag; at_target } query { tag; question; _ } =
  let find find key map =
    Option.value (find key map) ~default:Place_set.empty
  in
  let of_tag = find String.Map.find_opt tag names_of_tag in
  let at target = find Target_map.find_opt target at_target in
  let declaring =
    Place_set.union
      (at { goal = Declaration; of_tag = tag })
      (at { goal = Definition; of_tag = tag })
  in
  match query with
  | Targets (goal, _) -> [ Place_set.elements (at { goal; of_tag = tag }) ]
  | Highlights _ ->
      [
        Place_set.elements
          (Place_set.filter
             (fun (place : place) -> Path.equal place.path question.path)
             of_tag);
      ]
  | References _ ->
      [
        Place_set.elements of_tag;
        Place_set.elements (Place_set.diff of_tag declaring);
      ]
  | Summaries _ -> []

(* {1 The fixture as the answers have it} *)

let update place f labels =
  Place_map.update place
    (fun label -> Some (f (Option.value label ~default:no_label)))
    labels

let remove_tag tag label =
  { label with tags = String.Set.remove tag label.tags }

let add_tag tag label = { label with tags = String.Set.add tag label.tags }

let add_target target label =
  { label with targets = Targets.add target label.targets }

let remove_target target label =
  { label with targets = Targets.remove target label.targets }

(* [labels] without what they say that [query] gives the questions of [tag],
   which are in the files of [asked]. *)
let forget_answers asked tag labels query =
  let is_asked_in (place : place) =
    List.exists
      (fun { question; _ } -> Path.equal question.path place.path)
      asked
  in
  match query with
  | Targets (goal, _) ->
      Place_map.map (remove_target { goal; of_tag = tag }) labels
  | Highlights _ ->
      Place_map.mapi
        (fun place label ->
          if is_asked_in place then remove_tag tag label else label)
        labels
  | References _ -> Place_map.map (remove_tag tag) labels
  | Summaries _ -> labels

(* [labels] with what [query] gave a question that is now of the tag [name]. A
   name that the references leave out without the declarations is given [def],
   unless it has [decl] or [def] already. *)
let record_answers name labels (query, answers) =
  let add_to places f labels =
    List.fold_left (fun labels place -> update place f labels) labels places
  in
  match (query, answers) with
  | Targets (goal, _), [ places ] ->
      add_to places (add_target { goal; of_tag = name }) labels
  | Highlights _, [ places ] -> add_to places (add_tag name) labels
  | References _, [ including; excluding ] ->
      let declaring =
        Place_set.elements
          (Place_set.diff
             (Place_set.of_list including)
             (Place_set.of_list excluding))
      in
      let mark_declaring label =
        let has goal = Targets.mem { goal; of_tag = name } label.targets in
        if has Declaration || has Definition then label
        else add_target { goal = Definition; of_tag = name } label
      in
      labels
      |> add_to including (add_tag name)
      |> add_to declaring mark_declaring
  | Summaries _, [] -> labels
  | (Targets _ | Highlights _ | References _ | Summaries _), _ ->
      invalid_arg "an answer that is not of its query"

(* [entries] in groups that have one [key], each group in the order of
   [entries], and the groups in the order of their first entries. *)
let rec group_by equal key = function
  | [] -> []
  | first :: rest ->
      let same, others =
        List.partition (fun entry -> equal (key entry) (key first)) rest
      in
      (first :: same) :: group_by equal key others

(* Where the fixture asks [answered] as the answers have it: at its name, or at
   a place before it, if the name is not in its own highlights or references. *)
let asked_place queries { asked = { at; _ }; answers } =
  let own_names =
    List.concat
      (List.map2
         (fun query answers ->
           match (query, answers) with
           | (Highlights _ | References _), names :: _ -> [ names ]
           | (Targets _ | Highlights _ | References _ | Summaries _), _ -> [])
         queries answers)
  in
  if is_name at && not (List.for_all (List.exists (equal_place at)) own_names)
  then { at with span = Source.Span.make at.span.start at.span.start }
  else at

let numbered tag index =
  if index = 0 then tag else Format.asprintf "%s.%d" tag (index + 1)

(* [labels] with [tag] written again from [answered], its questions. The
   questions that got the same answers are one tag: the first ones keep [tag],
   and the others are [TAG.2], [TAG.3], and so on. The highlights are compared
   only in one file, as those of two files always differ. *)
let rewrite_tag queries tag answered labels =
  let asked = List.map (fun { asked; _ } -> asked) answered in
  let labels =
    List.fold_left
      (fun labels { at; _ } -> update at (remove_tag tag) labels)
      labels asked
  in
  let labels = List.fold_left (forget_answers asked tag) labels queries in
  let record labels (name, group) =
    List.fold_left
      (fun labels ({ answers; _ } as answered) ->
        List.fold_left (record_answers name)
          (update (asked_place queries answered) (add_tag name) labels)
          (List.combine queries answers))
      labels group
  in
  let answers_of ~highlights { answers; _ } =
    List.combine queries answers
    |> List.filter_map (fun (query, answer) ->
        match query with
        | Highlights _ -> if highlights then Some answer else None
        | Targets _ | References _ | Summaries _ ->
            if highlights then None else Some answer)
  in
  let name_groups (next, named) group =
    let in_files =
      group_by Path.equal (fun { asked; _ } -> asked.question.path) group
      |> List.map (group_by equal_answers (answers_of ~highlights:true))
    in
    let most =
      List.fold_left
        (fun most groups -> max most (List.length groups))
        0 in_files
    in
    ( next + most,
      named
      @ List.concat_map
          (List.mapi (fun index group -> (numbered tag (next + index), group)))
          in_files )
  in
  let _, named =
    group_by equal_answers (answers_of ~highlights:false) answered
    |> List.fold_left name_groups (0, [])
  in
  List.fold_left record labels named

let marks_of_labels labels diagnostics =
  let name_marks =
    Place_map.bindings labels
    |> List.filter_map (fun ((place : place), label) ->
        match text_of_label label with
        | "" -> None
        | text ->
            Some { Fixture.path = place.path; span = place.span; label = text })
  in
  let diagnostic_marks =
    List.map
      (fun ({ place; _ } as diagnostic) ->
        {
          Fixture.path = place.path;
          span = place.span;
          label = text_of_diagnostic diagnostic;
        })
      diagnostics
  in
  name_marks @ diagnostic_marks

(* {1 The check} *)

let tags_in_order asked =
  List.fold_left
    (fun tags { tag; _ } ->
      if List.exists (String.equal tag) tags then tags else tags @ [ tag ])
    [] asked

let line_of (fixture : Fixture.t) { path; offset } =
  let file =
    List.find
      (fun (file : Fixture.file) -> Path.equal file.path path)
      fixture.files
  in
  (Source.Lines.position (Source.Lines.of_text file.text) offset).line

let print_summaries fixture summary asked =
  let show = Option.value ~default:"nothing" in
  tags_in_order asked
  |> List.iter (fun tag ->
      let summaries =
        List.filter_map
          (fun { question; tag = of_tag; _ } ->
            if String.equal tag of_tag then Some (question, summary question)
            else None)
          asked
      in
      match group_by (Option.equal String.equal) snd summaries with
      | [ (_, text) :: _ ] -> Format.printf "%s: %s@." tag (show text)
      | [] | [ [] ] | _ :: _ :: _ ->
          List.iter
            (fun (question, text) ->
              Format.printf "%s (%a:%d): %s@." tag Path.pp question.path
                (line_of fixture question) (show text))
            summaries)

let check (fixture : Fixture.t) ~diagnostics queries =
  let paths files =
    Path.Set.of_list (List.map (fun (file : Fixture.file) -> file.path) files)
  in
  let in_fixture = paths fixture.files in
  let open_files =
    paths
      (List.filter
         (fun (file : Fixture.file) -> Fixture.is_open file.presence)
         fixture.files)
  in
  let labelled =
    List.map
      (fun (mark : Fixture.mark) ->
        ({ path = mark.path; span = mark.span }, label_of_mark mark))
      fixture.marks
  in
  let names =
    List.filter_map
      (function
        | place, Name label -> Some (place, label) | _, Diagnostic _ -> None)
      labelled
  in
  let written_diagnostics =
    List.filter_map
      (function
        | place, Diagnostic (severity, message) ->
            Some { place; severity; message }
        | _, Name _ -> None)
      labelled
  in
  let asked =
    List.concat_map
      (fun ((at : place), { tags; _ }) ->
        if Path.Set.mem at.path open_files then
          String.Set.elements tags
          |> List.map (fun tag ->
              { question = { path = at.path; offset = at.span.start }; tag; at })
        else [])
      names
  in
  let answered =
    List.map
      (fun asked ->
        {
          asked;
          answers = List.map (fun query -> answers query asked.question) queries;
        })
      asked
  in
  List.iter
    (fun { answers; _ } ->
      List.iter
        (List.iter
           (List.iter (fun (place : place) ->
                if not (Path.Set.mem place.path in_fixture) then
                  invalid_arg
                    (Format.asprintf
                       "an answer in %a, which is not in the fixture" Path.pp
                       place.path))))
        answers)
    answered;
  List.iter
    (function
      | Summaries summary -> print_summaries fixture summary asked
      | Targets _ | Highlights _ | References _ -> ())
    queries;
  let said = said_by names in
  let is_wrong { asked; answers } =
    not
      (equal_answers answers
         (List.map (fun query -> expected said query asked) queries))
  in
  let wrong_tags =
    List.filter is_wrong answered
    |> List.map (fun { asked; _ } -> asked.tag)
    |> String.Set.of_list
  in
  let diagnostics = List.sort compare_diagnostic diagnostics in
  let same_diagnostics =
    List.equal
      (fun a b -> compare_diagnostic a b = 0)
      (List.sort compare_diagnostic written_diagnostics)
      diagnostics
  in
  if not (String.Set.is_empty wrong_tags && same_diagnostics) then begin
    let labels =
      String.Set.fold
        (fun tag labels ->
          rewrite_tag queries tag
            (List.filter
               (fun { asked; _ } -> String.equal asked.tag tag)
               answered)
            labels)
        wrong_tags (Place_map.of_list names)
    in
    let marks = marks_of_labels labels diagnostics in
    Format.printf
      "The fixture as written:@.%s@.and as the answers have it:@.%s@."
      (Fixture.render fixture)
      (Fixture.render { fixture with marks });
    failwith "the answers are not those of the fixture"
  end
