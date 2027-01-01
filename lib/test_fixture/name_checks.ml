type goal = Marks.goal = Declaration | Definition
type place = Marks.place = { path : Path.t; span : Source.Span.t }
type question = Marks.point = { path : Path.t; offset : Source.Offset.t }

type diagnostic = Marks.diagnostic = {
  place : place;
  severity : Source.Diagnostic.severity;
  message : string;
}

type query =
  | Targets of goal * (question -> place list)
  | Highlights of (question -> place list)
  | Name_at of (question -> place option)
  | References of {
      including_declarations : question -> place list;
      excluding_declarations : question -> place list;
    }
  | Summaries of (question -> string option)

open Marks

let compare_place = Marks.compare_place
let equal_place a b = compare_place a b = 0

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
  | Name_at answer -> [ Option.to_list (answer question) ]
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
    (fun { names_of_tag; at_target } (place, { tags; targets; _ }) ->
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
  | Name_at _ ->
      [
        Place_set.elements
          (Place_set.filter
             (fun (place : place) ->
               Path.equal place.path question.path
               && Source.Offset.compare place.span.start question.offset <= 0
               && Source.Offset.compare question.offset place.span.stop <= 0)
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
  let asked_in =
    Path.Set.of_list (List.map (fun { question; _ } -> question.path) asked)
  in
  let is_asked_in (place : place) = Path.Set.mem place.path asked_in in
  match query with
  | Targets (goal, _) ->
      Place_map.map (remove_target { goal; of_tag = tag }) labels
  | Highlights _ | Name_at _ ->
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
  | (Highlights _ | Name_at _), [ places ] ->
      add_to places (add_tag name) labels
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
  | (Targets _ | Highlights _ | Name_at _ | References _ | Summaries _), _ ->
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
   a place before it, if the name is not in its own highlights or references,
   or is not the name at its start. *)
let asked_place queries { asked = { at; _ }; answers } =
  let own_names =
    List.concat
      (List.map2
         (fun query answers ->
           match (query, answers) with
           | (Highlights _ | Name_at _ | References _), names :: _ -> [ names ]
           | ( ( Targets _ | Highlights _ | Name_at _ | References _
               | Summaries _ ),
               _ ) ->
               [])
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
   only in one file, as those of two files always differ, and the name at each
   question not at all, as it is the name of that question. *)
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
            if highlights then None else Some answer
        | Name_at _ -> None)
  in
  let name_groups (next, named) group =
    let in_files =
      group_by Path.equal (fun { asked; _ } -> asked.question.path) group
      |> List.map (group_by equal_answers (answers_of ~highlights:true))
    in
    (* The groups of each file are numbered from [next], and the next tag
       comes after the most that a file has. *)
    let name_file (most, named) groups =
      let count, in_file =
        List.fold_left
          (fun (index, in_file) group ->
            (index + 1, (numbered tag (next + index), group) :: in_file))
          (0, []) groups
      in
      (max most count, named @ List.rev in_file)
    in
    let most, named = List.fold_left name_file (0, named) in_files in
    (next + most, named)
  in
  let _, named =
    group_by equal_answers (answers_of ~highlights:false) answered
    |> List.fold_left name_groups (0, [])
  in
  List.fold_left record labels named

(* {1 The check} *)

let print_summaries fixture summary asked =
  Marks.print_summaries fixture
    (List.map (fun { question; tag; at } -> (tag, at, summary question)) asked)

(* [label] without what only {!Occurrence_checks} checks. *)
let name_label_of_mark path label =
  if label.local then
    invalid_arg
      (Format.asprintf "%a: `local` is a word of Occurrence_checks" Path.pp path)
  else label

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
  let written, written_diagnostics = Marks.labels fixture in
  let written =
    Place_map.mapi
      (fun (place : place) label -> name_label_of_mark place.path label)
      written
  in
  let names =
    List.fold_left
      (fun (seen, names) (mark : Fixture.mark) ->
        let place = { path = mark.path; span = mark.span } in
        match Place_map.find_opt place written with
        | Some label when not (Place_set.mem place seen) ->
            (Place_set.add place seen, (place, label) :: names)
        | Some _ | None -> (seen, names))
      (Place_set.empty, []) fixture.marks
    |> snd |> List.rev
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
      | Targets _ | Highlights _ | Name_at _ | References _ -> ())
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
  if
    not
      (String.Set.is_empty wrong_tags
      && Marks.same_labels written written_diagnostics written diagnostics)
  then
    let labels =
      String.Set.fold
        (fun tag labels ->
          rewrite_tag queries tag
            (List.filter
               (fun { asked; _ } -> String.equal asked.tag tag)
               answered)
            labels)
        wrong_tags written
    in
    Marks.fail_with_answers fixture labels diagnostics
