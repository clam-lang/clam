type place = { path : Path.t; span : Source.Span.t }

let compare_place (a : place) (b : place) =
  match Path.compare a.path b.path with
  | 0 -> (
      match Source.Offset.compare a.span.start b.span.start with
      | 0 -> Source.Offset.compare a.span.stop b.span.stop
      | order -> order)
  | order -> order

module Place_map = Map.Make (struct
  type t = place

  let compare = compare_place
end)

type point = { path : Path.t; offset : Source.Offset.t }

let compare_point (a : point) (b : point) =
  match Path.compare a.path b.path with
  | 0 -> Source.Offset.compare a.offset b.offset
  | order -> order

module Point_map = Map.Make (struct
  type t = point

  let compare = compare_point
end)

type diagnostic = {
  place : place;
  severity : Source.Diagnostic.severity;
  message : string;
}

type goal = Declaration | Definition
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

type name_label = { tags : String.Set.t; targets : Targets.t; local : bool }

let no_label =
  { tags = String.Set.empty; targets = Targets.empty; local = false }

let merge_labels a b =
  {
    tags = String.Set.union a.tags b.tags;
    targets = Targets.union a.targets b.targets;
    local = a.local || b.local;
  }

let is_empty { tags; targets; local } =
  String.Set.is_empty tags && Targets.is_empty targets && not local

(* {1 Labels as text} *)

(* A word of a label that is not a tag. [def:elem::Key] is the definition of
   the tag [elem::Key], so only the first [:] ends the goal. *)
type word = Own of goal | Target of target | Local

let word_of_text = function
  | "decl" -> Some (Own Declaration)
  | "def" -> Some (Own Definition)
  | "local" -> Some Local
  | text -> (
      match String.index_opt text ':' with
      | None -> None
      | Some colon -> (
          let of_tag = String.drop (colon + 1) text in
          match String.take colon text with
          | "decl" -> Some (Target { goal = Declaration; of_tag })
          | "def" -> Some (Target { goal = Definition; of_tag })
          | _ -> None))

let name_label_of_words path words =
  let fail format =
    Format.kasprintf invalid_arg ("%a: " ^^ format) Path.pp path
  in
  let tag, words =
    match words with
    | first :: rest when Option.is_none (word_of_text first) ->
        (Some first, rest)
    | [] | _ :: _ -> (None, words)
  in
  let add label text =
    match (word_of_text text, tag) with
    | Some (Own goal), Some of_tag ->
        { label with targets = Targets.add { goal; of_tag } label.targets }
    | Some (Own _), None -> fail "`%s` with no tag before it" text
    | Some (Target target), _ ->
        { label with targets = Targets.add target label.targets }
    | Some Local, _ -> { label with local = true }
    | None, _ -> fail "`%s` is not a word of a label" text
  in
  List.fold_left add
    {
      no_label with
      tags = Option.fold ~none:String.Set.empty ~some:String.Set.singleton tag;
    }
    words

type label = Name of name_label | Diagnostic of diagnostic

let label_of_mark ({ path; span; label } : Fixture.mark) =
  let message_after word =
    String.trim (String.drop (String.length word) (String.trim label))
  in
  let diagnostic severity word =
    Diagnostic
      { place = { path; span }; severity; message = message_after word }
  in
  match String.split_on_char ' ' label |> List.filter (( <> ) "") with
  | "error:" :: _ -> diagnostic Error "error:"
  | "warning:" :: _ -> diagnostic Warning "warning:"
  | words -> Name (name_label_of_words path words)

let text_of_label { tags; targets; local } =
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
  String.concat " "
    (tag_words
    @ (if local then [ "local" ] else [])
    @ List.map word (owned @ others))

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

(* {1 What a fixture says} *)

let labels (fixture : Fixture.t) =
  List.fold_left
    (fun (names, diagnostics) mark ->
      match label_of_mark mark with
      | Name label ->
          let place = { path = mark.path; span = mark.span } in
          ( Place_map.update place
              (fun written ->
                Some
                  (merge_labels label (Option.value written ~default:no_label)))
              names,
            diagnostics )
      | Diagnostic diagnostic -> (names, diagnostic :: diagnostics))
    (Place_map.empty, []) fixture.marks
  |> fun (names, diagnostics) -> (names, List.rev diagnostics)

let same_labels names diagnostics names' diagnostics' =
  let texts names =
    Place_map.filter_map
      (fun _ label ->
        if is_empty label then None else Some (text_of_label label))
      names
  in
  let sorted = List.sort compare_diagnostic in
  Place_map.equal String.equal (texts names) (texts names')
  && List.equal
       (fun a b -> compare_diagnostic a b = 0)
       (sorted diagnostics) (sorted diagnostics')

let marks_of names diagnostics =
  let name_marks =
    Place_map.bindings names
    |> List.filter_map (fun ((place : place), label) ->
        if is_empty label then None
        else
          Some
            {
              Fixture.path = place.path;
              span = place.span;
              label = text_of_label label;
            })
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

let fail_with_answers ?(other_marks = []) (fixture : Fixture.t) names
    diagnostics =
  Format.printf "The fixture as written:@.%s@.and as the answers have it:@.%s@."
    (Fixture.render fixture)
    (Fixture.render
       { fixture with marks = marks_of names diagnostics @ other_marks });
  failwith "the answers are not those of the fixture"

(* {1 Summaries} *)

(* [summary] on one line, with the indentation of each of its lines gone. *)
let on_one_line summary =
  String.split_on_char '\n' summary
  |> List.map String.trim
  |> List.filter (fun line -> not (String.equal line ""))
  |> String.concat " "

(* The lines of [places] with the summary of each under it, as marks of a
   fixture, and the path of each file before its lines if [fixture] has more
   than one file. *)
let print_places (fixture : Fixture.t) places =
  let several_files = List.compare_length_with fixture.files 1 > 0 in
  let text_of path =
    (List.find
       (fun (file : Fixture.file) -> Path.equal file.path path)
       fixture.files)
      .text
  in
  let line_start ({ path; span } : place) =
    let lines = Source.Lines.of_text (text_of path) in
    let line = (Source.Lines.position lines span.start).line in
    match Source.Lines.start lines line with
    | Some start -> (path, start)
    | None -> invalid_arg "a place in no line of its file"
  in
  let same_line (path, start) (path', start') =
    Path.equal path path' && Source.Offset.equal start start'
  in
  let lines =
    List.fold_left
      (fun lines ((place : place), summary) ->
        let key = line_start place in
        let mark =
          { Fixture.path = place.path; span = place.span; label = summary }
        in
        match lines with
        | (key', marks) :: rest when same_line key key' ->
            (key, mark :: marks) :: rest
        | [] | _ :: _ -> (key, [ mark ]) :: lines)
      [] places
    |> List.rev
  in
  let _ =
    List.fold_left
      (fun previous ((path, start), marks) ->
        let text = text_of path in
        let start = Source.Offset.to_int start in
        let stop =
          match String.index_from_opt text start '\n' with
          | Some newline -> newline + 1
          | None -> String.length text
        in
        let shift offset =
          Source.Offset.of_int (Source.Offset.to_int offset - start)
        in
        let marks =
          List.rev_map
            (fun (mark : Fixture.mark) ->
              {
                mark with
                span =
                  Source.Span.make (shift mark.span.start)
                    (shift mark.span.stop);
              })
            marks
        in
        let file =
          {
            Fixture.path;
            presence = Open;
            text = String.sub text start (stop - start);
          }
        in
        let rendered = Fixture.render { files = [ file ]; links = []; marks } in
        let header = Format.asprintf "//- /%a\n" Path.pp path in
        let rendered =
          if String.starts_with ~prefix:header rendered then
            String.drop (String.length header) rendered
          else rendered
        in
        if several_files && not (Option.equal Path.equal previous (Some path))
        then print_string header;
        print_string rendered;
        Some path)
      None lines
  in
  ()

let print_summaries fixture summaries =
  let show = Option.value ~default:"nothing" in
  let of_tag =
    List.fold_left
      (fun map (tag, place, text) ->
        String.Map.update tag
          (fun found -> Some ((place, text) :: Option.value found ~default:[]))
          map)
      String.Map.empty summaries
  in
  let print tag =
    match List.rev (String.Map.find tag of_tag) with
    | (_, first) :: rest
      when List.for_all
             (fun (_, text) -> Option.equal String.equal first text)
             rest ->
        Format.printf "%s: %s@." tag (show first)
    | summaries ->
        Format.printf "%s, which differs:@." tag;
        print_places fixture
          (List.map
             (fun (place, text) -> (place, on_one_line (show text)))
             summaries)
  in
  let _ =
    List.fold_left
      (fun printed (tag, _, _) ->
        if String.Set.mem tag printed then printed
        else (
          print tag;
          String.Set.add tag printed))
      String.Set.empty summaries
  in
  ()
