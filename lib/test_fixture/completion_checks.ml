type item = { inserted : string; kind : string }
type operator_edit = { operator : Source.Span.t; by : string }

type answer = {
  replaces : Source.Span.t;
  operator_edit : operator_edit option;
  items : item list;
}

let offers_word = "offers"
let is_question label = String.starts_with ~prefix:offers_word label

(* What a label says: the word that is replaced, the operator before it with what
   it becomes, and the items, as they are written, in the order of the words. *)
type offer = {
  replaced : string;
  operator : (string * string) option;
  offered : string list;
}

let nothing = { replaced = ""; operator = None; offered = [] }

let equal_offer a b =
  String.equal a.replaced b.replaced
  && Option.equal
       (fun (operator, by) (other, other_by) ->
         String.equal operator other && String.equal by other_by)
       a.operator b.operator
  && List.equal String.equal a.offered b.offered

(* [offers: ITEMS] or [offers: nothing], where [for WORD] and [with OPERATOR as
   OTHER] can come before the colon. *)
let offer_of_label label =
  match String.index_opt label ':' with
  | None -> Format.kasprintf invalid_arg "a label with no `:`: %s" label
  | Some colon ->
      let before = String.sub label 0 colon in
      let replaced, operator =
        match String.split_on_char ' ' before with
        | [ _ ] -> ("", None)
        | [ _; "for"; word ] -> (word, None)
        | [ _; "with"; operator; "as"; by ] -> ("", Some (operator, by))
        | [ _; "for"; word; "with"; operator; "as"; by ] ->
            (word, Some (operator, by))
        | _ -> Format.kasprintf invalid_arg "a label that is no offer: %s" label
      in
      let items = String.trim (String.drop (colon + 1) label) in
      if String.equal items "nothing" then nothing
      else
        {
          replaced;
          operator;
          offered =
            String.split_on_char ',' items
            |> List.map String.trim |> List.sort String.compare;
        }

let label_of_offer = function
  | { offered = []; _ } -> offers_word ^ ": nothing"
  | { replaced; operator; offered } ->
      let replaced =
        if String.equal replaced "" then "" else " for " ^ replaced
      in
      let operator =
        Option.fold operator ~none:"" ~some:(fun (operator, by) ->
            Format.sprintf " with %s as %s" operator by)
      in
      Format.sprintf "%s%s%s: %s" offers_word replaced operator
        (String.concat ", " offered)

(* A question: where the cursor is, and what the label offers there. *)
type asked = { at : Marks.place; expected : offer }

let text_of (fixture : Fixture.t) path =
  List.find_map
    (fun (file : Fixture.file) ->
      if Path.equal file.path path then Some file.text else None)
    fixture.files
  |> Option.get

let offer_of_answer fixture ({ path; span } : Marks.place) = function
  | None -> nothing
  | Some { items = []; _ } ->
      Format.kasprintf failwith "%a: an answer with no items" Path.pp path
  | Some { replaces; operator_edit; items } ->
      if
        Source.Offset.compare span.start replaces.start < 0
        || Source.Offset.compare replaces.stop span.start < 0
      then
        Format.kasprintf failwith "%a: the cursor at %a replaces %a" Path.pp
          path Source.Span.pp span Source.Span.pp replaces;
      let text = text_of fixture path in
      {
        replaced = Source.Span.text text replaces;
        operator =
          Option.map
            (fun { operator; by } -> (Source.Span.text text operator, by))
            operator_edit;
        offered =
          List.map
            (fun { inserted; kind } -> Format.sprintf "%s %s" inserted kind)
            items
          |> List.sort String.compare;
      }

let check (fixture : Fixture.t) ~diagnostics complete =
  let questions, other_marks =
    List.partition
      (fun ({ label; _ } : Fixture.mark) -> is_question (String.trim label))
      fixture.marks
  in
  let names, written_diagnostics =
    Marks.labels { fixture with marks = other_marks }
  in
  if not (Marks.Place_map.is_empty names) then
    invalid_arg "a completion has no label but `offers` and diagnostics";
  let asked =
    List.map
      (fun ({ path; span; label } : Fixture.mark) ->
        { at = { path; span }; expected = offer_of_label (String.trim label) })
      questions
  in
  let answers =
    List.map
      (fun { at; _ } ->
        complete ({ path = at.path; offset = at.span.start } : Marks.point)
        |> offer_of_answer fixture at)
      asked
  in
  if
    not
      (Marks.same_labels names written_diagnostics names diagnostics
      && List.for_all2
           (fun { expected; _ } answer -> equal_offer expected answer)
           asked answers)
  then
    Marks.fail_with_answers
      ~other_marks:
        (List.map2
           (fun { at; _ } answer : Fixture.mark ->
             { path = at.path; span = at.span; label = label_of_offer answer })
           asked answers)
      fixture names diagnostics

let edited text edits =
  let from_end ((a : Source.Span.t), _) ((b : Source.Span.t), _) =
    Source.Offset.compare b.start a.start
  in
  let add (before, after) (({ start; stop } : Source.Span.t), by) =
    let start = Source.Offset.to_int start
    and stop = Source.Offset.to_int stop in
    if stop > before then invalid_arg "edits that overlap";
    (start, by :: String.sub text stop (before - stop) :: after)
  in
  let before, after =
    List.sort from_end edits |> List.fold ~init:(String.length text, []) add
  in
  String.concat "" (String.sub text 0 before :: after)
