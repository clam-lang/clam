(* Ask [Semantic] about the names of a fixture of [Test_fixture], as an editor
   or an indexer does, and check the answers against its labels. The directory
   of the fixture is the one folder of the workspace, unless the test names
   others, and the files that are open in the fixture are open in the
   workspace. *)

open Test_fixture

let is_clam path =
  match Path.extension path with
  | Some ("clm" | "clmi") -> true
  | Some _ | None -> false

(* A workspace of the files of a fixture, in a directory of its own. *)
type context = {
  fixture : Fixture.t;
  directory : Path.t;
  workspace : Semantic.Workspace.t;
}

let with_workspace ?(folders = []) text f =
  let fixture = Fixture.parse text in
  Fs.with_temporary_directory ~prefix:"semantic" @@ fun directory ->
  Fixture.write fixture directory;
  let folders =
    match folders with
    | [] -> [ directory ]
    | folders -> List.map (fun folder -> Path.(directory / folder)) folders
  in
  f
    {
      fixture;
      directory;
      workspace =
        Semantic.Workspace.make
          ~header_directories:C_compiler.(header_directories clang)
          ~header_cache:(C_headers.Cache.create ())
          ~interface_store:(Interface_artifact.Store.create ())
          ~folders ~analysed:[]
          (List.filter_map
             (fun ({ path; presence; text } : Fixture.file) ->
               if Fixture.is_open presence then
                 Some
                   ({ path = Path.join directory path; text }
                     : Semantic.Workspace.open_file)
               else None)
             fixture.files);
    }

let analysis { directory; workspace; _ } path =
  match Semantic.Workspace.analysis workspace (Path.join directory path) with
  | Error failure -> failwith failure
  | Ok analysis -> analysis

(* The diagnostics of each file of Clam. *)
let diagnostics ({ fixture; _ } as context) =
  let of_file ({ path; _ } : Fixture.file) =
    List.map
      (fun ({ severity; location; message; _ } : Source.Diagnostic.t) ->
        let span =
          match location with
          | At span -> span
          | In_file ->
              Source.Span.make Source.Offset.start_of_file
                Source.Offset.start_of_file
        in
        ({ place = { path; span }; severity; message } : Marks.diagnostic))
      (analysis context path).diagnostics
  in
  List.concat_map
    (fun (file : Fixture.file) ->
      if is_clam file.path then of_file file else [])
    fixture.files

(* {1 The queries of an editor} *)

type query = Hover | Declaration | Definition | Highlight | References

let check queries text =
  with_workspace text @@ fun ({ fixture; directory; workspace } as context) ->
  let place path span : Name_checks.place =
    { path = Path.relative_to ~directory path; span }
  in
  let absolute ({ path; _ } : Name_checks.question) =
    Path.join directory path
  in
  let targets goal (question : Name_checks.question) =
    Semantic.Definition.at goal workspace (absolute question) question.offset
    |> List.map (fun ({ path; span; _ } : Semantic.Definition.target) ->
        place path span)
  in
  let references ~include_declaration (question : Name_checks.question) =
    Semantic.References.in_workspace workspace ~include_declaration
      (absolute question) question.offset
    |> List.concat_map
         (fun ({ path; names; _ } : Semantic.References.file_references) ->
           List.map (place path) names)
  in
  let query : query -> Name_checks.query = function
    | Hover ->
        Summaries
          (fun question ->
            Semantic.Summary.at workspace (absolute question) question.offset
            |> Option.map (fun ({ text; _ } : Semantic.Summary.t) -> text))
    | Declaration -> Targets (Declaration, targets Declaration)
    | Definition -> Targets (Definition, targets Definition)
    | Highlight ->
        Highlights
          (fun question ->
            Semantic.References.in_file workspace (absolute question)
              question.offset
            |> List.map (place (absolute question)))
    | References ->
        References
          {
            including_declarations = references ~include_declaration:true;
            excluding_declarations = references ~include_declaration:false;
          }
  in
  Name_checks.check fixture ~diagnostics:(diagnostics context)
    (List.map query queries)

(* {1 The names of each file, as an indexer sees them} *)

(* The places of a moniker, from the directory of the fixture. *)
let points ~directory places =
  List.map
    (fun ({ path; start } : Semantic.Identity.place) : Marks.point ->
      { path = Path.relative_to ~directory path; offset = start })
    places

let occurrence ~directory
    ({ span; role; moniker; defined_by; _ } : Semantic.Occurrences.t) :
    Occurrence_checks.occurrence =
  {
    span;
    role =
      (match role with
      | Defines -> Defines
      | Declares -> Declares
      | Uses -> Uses);
    moniker =
      (match moniker with
      | Global places -> Global (points ~directory places)
      | Local number -> Local number);
    defined_by =
      Option.map
        (function
          | Semantic.Moniker.Global places -> points ~directory places
          | Local _ -> invalid_arg "a local defined by a local")
        defined_by;
  }

(* Check the names of each file of Clam ([Occurrences.in_file]). [folders] are
   the folders of the workspace, from the directory of the fixture. With
   [summaries], print what each tag stands for ([Summary.of_referent]). *)
let check_occurrences ?folders ?(summaries = false) text =
  with_workspace ?folders text
  @@ fun ({ fixture; directory; workspace } as context) ->
  let found =
    List.filter_map
      (fun ({ path; _ } : Fixture.file) ->
        if is_clam path then
          Some
            ( path,
              Semantic.Occurrences.in_file workspace (Path.join directory path)
            )
        else None)
      fixture.files
  in
  let summary =
    if summaries then
      let referents =
        List.fold_left
          (fun referents (path, found) ->
            List.fold_left
              (fun referents ({ span; referent; _ } : Semantic.Occurrences.t) ->
                Marks.Place_map.add { path; span } (path, referent) referents)
              referents found)
          Marks.Place_map.empty found
      in
      Some
        (fun place ->
          let path, referent = Marks.Place_map.find place referents in
          Semantic.Summary.of_referent workspace (analysis context path)
            referent)
    else None
  in
  let directory = Fs.canonicalize directory in
  Occurrence_checks.check ?summary fixture ~diagnostics:(diagnostics context)
    (List.map
       (fun (path, found) -> (path, List.map (occurrence ~directory) found))
       found)

(* {1 Renames} *)

(* Check what a rename to [new_name] changes at each question of a fixture
   ([Rename_checks]). [folders] are as for [check_occurrences]. *)
let check_rename ?folders ?(new_name = "renamed") text =
  with_workspace ?folders text
  @@ fun ({ fixture; directory; workspace } as context) ->
  let relative path = Path.relative_to ~directory path in
  let rename ({ path; offset } : Marks.point) : Rename_checks.answer =
    match
      Semantic.Rename.at workspace (Path.join directory path) offset ~new_name
    with
    | Ok files ->
        Renamed
          (List.concat_map
             (fun ({ path; spans; text = _ } : Semantic.Rename.file_edits) ->
               List.map
                 (fun span : Marks.place -> { path = relative path; span })
                 spans)
             files)
    | Error refusal ->
        let directory = Format.asprintf "%a/" Path.pp directory in
        Refused
          (Semantic.Rename.refusal_message refusal
          |> String.split_on_char '`'
          |> List.map (fun part ->
              if String.starts_with ~prefix:directory part then
                String.drop (String.length directory) part
              else part)
          |> String.concat "`")
  in
  Rename_checks.check fixture ~diagnostics:(diagnostics context) rename

(* {1 Completion} *)

let word_of_kind : Semantic.Completion.kind -> string = function
  | Entity Function -> "function"
  | Entity Variable -> "variable"
  | Entity Type -> "type"
  | Entity Constant -> "constant"
  | Module -> "module"
  | Functor -> "functor"
  | Module_type -> "module type"
  | Member -> "member"

(* Check what is offered at each cursor of a fixture ([Completion_checks]). *)
let check_completion text =
  with_workspace text @@ fun ({ fixture; directory; workspace } as context) ->
  Completion_checks.check fixture ~diagnostics:(diagnostics context)
    (fun { path; offset } ->
      Semantic.Completion.at workspace (Path.join directory path) offset
      |> Option.map
           (fun
             ({ replaces; operator_edit; items; text = _ } :
               Semantic.Completion.t)
             :
             Completion_checks.answer
           ->
             {
               replaces;
               operator_edit =
                 Option.map
                   (fun ({ operator; by } : Semantic.Completion.operator_edit) :
                        Completion_checks.operator_edit -> { operator; by })
                   operator_edit;
               items =
                 List.map
                   (fun ({ text; kind; name = _ } : Semantic.Completion.item) :
                        Completion_checks.item ->
                     { inserted = text; kind = word_of_kind kind })
                   items;
             }))

(* {1 The kinds of names} *)

let word_of_name_kind : Semantic.Name_kinds.kind -> string = function
  | Module -> "module"
  | Functor -> "functor"
  | Module_type -> "module type"
  | Type -> "type"
  | Function -> "function"
  | Parameter -> "parameter"
  | Variable -> "variable"
  | Constant -> "constant"
  | Enumerator -> "enumerator"
  | Member -> "member"

let word_of_modifier : Semantic.Name_kinds.modifier -> string = function
  | Readonly -> "readonly"
  | Abstract -> "abstract"
  | In_system_header -> "system"

(* Print the files with the kind of each name and each diagnostic as a mark
   under it. *)
let print_name_kinds text =
  with_workspace text @@ fun ({ fixture; directory; workspace } as context) ->
  let marks_of_names ({ path; _ } : Fixture.file) =
    Semantic.Name_kinds.in_file workspace (Path.join directory path)
    |> List.map
         (fun
           ({ span; kind; modifiers; site } : Semantic.Name_kinds.t)
           :
           Fixture.mark
         ->
           let site =
             match site with
             | Declares_here _ -> [ "declared" ]
             | Uses_here -> []
           in
           {
             path;
             span;
             label =
               String.concat " "
                 ((word_of_name_kind kind :: site)
                 @ List.map word_of_modifier modifiers);
           })
  in
  let mark_of_diagnostic ({ place; message; _ } : Marks.diagnostic) :
      Fixture.mark =
    { path = place.path; span = place.span; label = "diagnostic: " ^ message }
  in
  let clam_files =
    List.filter (fun ({ path; _ } : Fixture.file) -> is_clam path) fixture.files
  in
  {
    fixture with
    marks =
      List.concat_map marks_of_names clam_files
      @ List.map mark_of_diagnostic (diagnostics context);
  }
  |> Fixture.render |> print_string

(* Take the item that the label of each mark names, with the cursor at the mark.
   Then print the files that this changes, and what is wrong with them. *)
let print_completed text =
  with_workspace text @@ fun { fixture; directory; workspace } ->
  let edits_at ({ span; label; _ } : Fixture.mark) path =
    let name = String.trim label in
    match Semantic.Completion.at workspace path span.start with
    | None ->
        Format.kasprintf failwith "nothing is offered at %a for `%s`"
          Source.Span.pp span name
    | Some { replaces; operator_edit; items; text = _ } -> (
        match
          List.find_opt
            (fun (item : Semantic.Completion.item) ->
              String.equal item.name name)
            items
        with
        | None -> Format.kasprintf failwith "`%s` is not offered" name
        | Some { text; _ } ->
            (replaces, text)
            :: (Option.to_list operator_edit
               |> List.map
                    (fun
                      ({ operator; by } : Semantic.Completion.operator_edit) ->
                      (operator, by))))
  in
  let complete ({ path; text; _ } : Fixture.file) =
    let absolute = Path.join directory path in
    match
      fixture.marks
      |> List.filter (fun (mark : Fixture.mark) -> Path.equal mark.path path)
      |> List.concat_map (fun mark -> edits_at mark absolute)
    with
    | [] -> ()
    | edits -> (
        let text = Completion_checks.edited text edits in
        print_string text;
        match
          Semantic.Workspace.check_edited workspace
            [ { path = absolute; text } ]
            [ absolute ]
        with
        | [ Ok { diagnostics; _ } ] ->
            List.iter
              (fun ({ message; _ } : Source.Diagnostic.t) ->
                print_endline message)
              diagnostics
        | [ Error failure ] -> failwith failure
        | [] | _ :: _ :: _ -> failwith "the check of one file")
  in
  List.iter complete fixture.files

(* Print the names that are offered with the cursor at each mark, in their
   order, after the label of the mark. *)
let print_offered text =
  with_workspace text @@ fun { fixture; directory; workspace } ->
  List.iter
    (fun ({ path; span; label } : Fixture.mark) ->
      let names =
        match
          Semantic.Completion.at workspace (Path.join directory path) span.start
        with
        | None -> []
        | Some { items; _ } ->
            List.map
              (fun ({ name; _ } : Semantic.Completion.item) -> name)
              items
      in
      Format.printf "%s: %s@." (String.trim label) (String.concat ", " names))
    fixture.marks
