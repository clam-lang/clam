(* Ask the queries of [Semantic] about places in files, as an editor asks them,
   and print each answer on a line: the text of the place, then what was found.
   A place found is a file and a range of lines and columns, from 1, as
   [main.clm:4:8-4:11], or only the range in the file of the question. *)

(* Where a question is asked, by the [n]th place a text is in a file. *)
type place = { file : string; text : string; nth : int }

let place ?(nth = 0) file text = { file; text; nth }

let offset_of source { text; nth; _ } =
  let rec find from left =
    let here = String.slice ~start:from ~stop:(from + String.length text) in
    match (String.equal (here source) text, left) with
    | true, 0 -> from
    | true, _ -> find (from + 1) (left - 1)
    | false, _ -> find (from + 1) left
  in
  Source.Offset.of_int (find 0 nth)

let path_in directory name = Path.join directory (Path.of_string name)

let show_range text (span : Source.Span.t) =
  let lines = Source.Lines.of_text text in
  let point offset =
    let { Source.Lines.line; column } = Source.Lines.position lines offset in
    Format.asprintf "%d:%d" line column
  in
  point span.start ^ "-" ^ point span.stop

let show_place directory ~path ~text span =
  Format.asprintf "%a:%s" Path.pp
    (Path.relative_to ~directory path)
    (show_range text span)

let show_places = function
  | [] -> "nothing"
  | places -> String.concat ", " places

(* [ask ~saved files places answer] prints [answer workspace place] for each
   place. The [files] are open, and the [saved] ones only on disk, in a new
   directory, which is the one folder of the workspace. *)
let ask ?(saved = []) files places answer =
  Fs.with_temporary_directory ~prefix:"semantic" @@ fun directory ->
  List.iter
    (fun (name, text) ->
      let path = path_in directory name in
      Option.iter Fs.make_directory (Path.parent path);
      Fs.write path text)
    saved;
  let workspace =
    Semantic.Workspace.make
      ~header_cache:(C_headers.Cache.create ())
      ~folders:[ directory ] ~analysed:[]
      (List.map
         (fun (name, text) : Semantic.Workspace.open_file ->
           { path = path_in directory name; text })
         files)
  in
  List.iter
    (fun place ->
      let source =
        match
          List.find_opt (fun (name, _) -> String.equal name place.file) files
        with
        | Some (_, source) -> source
        | None -> failwith ("no open file " ^ place.file)
      in
      let path = path_in directory place.file in
      Format.printf "%s -> %s@." place.text
        (answer ~directory workspace path source (offset_of source place)))
    places

let hover ?saved files places =
  ask ?saved files places (fun ~directory:_ workspace path _ offset ->
      match Semantic.Summary.at workspace path offset with
      | Some { text; _ } -> text
      | None -> "nothing")

let go goal ?saved files places =
  ask ?saved files places (fun ~directory workspace path _ offset ->
      Semantic.Definition.at goal workspace path offset
      |> List.map (fun ({ path; text; span; _ } : Semantic.Definition.target) ->
          show_place directory ~path ~text span)
      |> show_places)

let declaration ?saved files places =
  go Semantic.Definition.Declaration ?saved files places

let definition ?saved files places =
  go Semantic.Definition.Definition ?saved files places

(* The names in the file of the question that are the same thing. *)
let highlight files places =
  ask files places (fun ~directory:_ workspace path source offset ->
      Semantic.References.in_file workspace path offset
      |> List.map (show_range source)
      |> show_places)

let references ?saved ?(include_declaration = true) files places =
  ask ?saved files places (fun ~directory workspace path _ offset ->
      Semantic.References.in_workspace workspace ~include_declaration path
        offset
      |> List.concat_map
           (fun ({ path; text; names } : Semantic.References.file_references) ->
             List.map (show_place directory ~path ~text) names)
      |> show_places)
