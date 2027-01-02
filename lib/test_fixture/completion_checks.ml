type item = { inserted : string; kind : string }
type answer = { replaces : Source.Span.t; items : item list }

let offers_word = "offers"
let is_question label = String.starts_with ~prefix:offers_word label

(* What a label says: the word that is replaced and the items, as they are
   written, in the order of the words. *)
type offer = { replaced : string; offered : string list }

let nothing = { replaced = ""; offered = [] }

let equal_offer a b =
  String.equal a.replaced b.replaced
  && List.equal String.equal a.offered b.offered

(* [offers: ITEMS], [offers for WORD: ITEMS] or [offers: nothing]. *)
let offer_of_label label =
  match String.index_opt label ':' with
  | None -> Format.kasprintf invalid_arg "a label with no `:`: %s" label
  | Some colon ->
      let before = String.sub label 0 colon in
      let replaced =
        match String.split_on_char ' ' before with
        | [ _ ] -> ""
        | [ _; "for"; word ] -> word
        | _ -> Format.kasprintf invalid_arg "a label that is no offer: %s" label
      in
      let items = String.trim (String.drop (colon + 1) label) in
      if String.equal items "nothing" then nothing
      else
        {
          replaced;
          offered =
            String.split_on_char ',' items
            |> List.map String.trim |> List.sort String.compare;
        }

let label_of_offer = function
  | { offered = []; _ } -> offers_word ^ ": nothing"
  | { replaced; offered } ->
      let replaced =
        if String.equal replaced "" then "" else " for " ^ replaced
      in
      Format.sprintf "%s%s: %s" offers_word replaced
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
  | Some { replaces; items } ->
      if
        Source.Offset.compare span.start replaces.start < 0
        || Source.Offset.compare replaces.stop span.start < 0
      then
        Format.kasprintf failwith "%a: the cursor at %a replaces %a" Path.pp
          path Source.Span.pp span Source.Span.pp replaces;
      {
        replaced = Source.Span.text (text_of fixture path) replaces;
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
