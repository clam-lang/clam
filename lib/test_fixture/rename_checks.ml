open Marks

type answer = Renamed of place list | Refused of string

let refused_word = "refused:"

(* The message of a mark [refused: MESSAGE], or [None] for any other mark. *)
let refusal_of_mark ({ label; _ } : Fixture.mark) =
  let label = String.trim label in
  if String.starts_with ~prefix:refused_word label then
    Some (String.trim (String.drop (String.length refused_word) label))
  else None

let equal_answer a b =
  match (a, b) with
  | Renamed a, Renamed b -> List.equal (fun a b -> compare_place a b = 0) a b
  | Refused a, Refused b -> String.equal a b
  | Renamed _, Refused _ | Refused _, Renamed _ -> false

(* A question: a name with a tag, or a mark [refused: MESSAGE], in a file that
   is open. [tag] is the word that the names of its answer get. *)
type asked = { tag : string; at : place }

(* The tag of a name, which is the only word of its label. *)
let tag_of (place : place) ({ tags; targets; local } : name_label) =
  if (not (Targets.is_empty targets)) || local then
    Format.kasprintf invalid_arg "%a: a rename has no `decl`, `def` or `local`"
      Path.pp place.path;
  match String.Set.elements tags with
  | [ tag ] -> tag
  | [] | _ :: _ :: _ -> invalid_arg "a name with no tag, or with two"

(* A set of questions of one tag that got one answer, and the tag that the
   answer has: the tag itself for the first set, and [TAG.2] and so on for the
   others. *)
type group = { of_tag : string; answer : answer; label : string }

let group_of groups { tag; _ } answer =
  match
    List.find_opt
      (fun { of_tag; answer = answer'; _ } ->
        String.equal of_tag tag && equal_answer answer answer')
      groups
  with
  | Some _ -> groups
  | None ->
      let others =
        List.filter (fun { of_tag; _ } -> String.equal of_tag tag) groups
      in
      let label =
        match others with
        | [] -> tag
        | _ :: _ ->
            Format.sprintf "%s.%d" tag
              (List.fold_left (fun count _ -> count + 1) 1 others)
      in
      groups @ [ { of_tag = tag; answer; label } ]

(* The answers as the labels of the names, and the refusals, as [labels] has
   those of the fixture. *)
let labels_of_answers answered =
  let groups =
    List.fold_left
      (fun groups (asked, answer) -> group_of groups asked answer)
      [] answered
  in
  let names =
    List.fold_left
      (fun names { answer; label; _ } ->
        match answer with
        | Renamed places ->
            List.fold_left
              (fun names place ->
                Place_map.update place
                  (fun written ->
                    Some
                      (merge_labels
                         { no_label with tags = String.Set.singleton label }
                         (Option.value written ~default:no_label)))
                  names)
              names places
        | Refused _ -> names)
      Place_map.empty groups
  in
  let refusals =
    List.filter_map
      (fun ({ at; _ }, answer) ->
        match answer with
        | Refused message -> Some (at, message)
        | Renamed _ -> None)
      answered
  in
  (names, refusals)

let compare_refusal (place, message) (place', message') =
  match compare_place place place' with
  | 0 -> String.compare message message'
  | order -> order

let refusal_mark ((place : place), message) =
  {
    Fixture.path = place.path;
    span = place.span;
    label = refused_word ^ " " ^ message;
  }

let check (fixture : Fixture.t) ~diagnostics rename =
  let refused_marks, other_marks =
    List.partition
      (fun mark -> Option.is_some (refusal_of_mark mark))
      fixture.marks
  in
  let names, written_diagnostics =
    Marks.labels { fixture with marks = other_marks }
  in
  let refusals =
    List.filter_map
      (fun ({ path; span; _ } as mark : Fixture.mark) ->
        refusal_of_mark mark
        |> Option.map (fun message -> ({ path; span }, message)))
      refused_marks
  in
  let is_open (place : place) =
    List.exists
      (fun (file : Fixture.file) ->
        Path.equal file.path place.path && Fixture.is_open file.presence)
      fixture.files
  in
  let asked =
    (Place_map.bindings names
    |> List.map (fun (at, label) -> { tag = tag_of at label; at }))
    @ List.map (fun (at, _) -> { tag = "renamed"; at }) refusals
    |> List.filter (fun { at; _ } -> is_open at)
  in
  let answered =
    List.map
      (fun ({ at; _ } as asked) ->
        let answer =
          match rename ({ path = at.path; offset = at.span.start } : point) with
          | Renamed places -> Renamed (List.sort compare_place places)
          | Refused _ as refused -> refused
        in
        (asked, answer))
      asked
  in
  let answer_names, answer_refusals = labels_of_answers answered in
  if
    not
      (Marks.same_labels names written_diagnostics answer_names diagnostics
      && List.equal
           (fun a b -> compare_refusal a b = 0)
           (List.sort compare_refusal refusals)
           (List.sort compare_refusal answer_refusals))
  then
    Marks.fail_with_answers
      ~other_marks:(List.map refusal_mark answer_refusals)
      fixture answer_names diagnostics
