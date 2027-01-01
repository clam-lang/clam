(* Ask the queries of [Semantic] at the questions of a fixture of
   [Test_fixture], as an editor asks them, and check the answers against its
   labels ([Test_fixture.Name_checks]). The directory of the fixture is the one
   folder of the workspace, and the files that are open in the fixture are
   open in the workspace. *)

open Test_fixture

type query = Hover | Declaration | Definition | Highlight | References

let is_clam path =
  match Path.extension path with
  | Some ("clm" | "clmi") -> true
  | Some _ | None -> false

let check queries text =
  let fixture = Fixture.parse text in
  Fs.with_temporary_directory ~prefix:"semantic" @@ fun directory ->
  Fixture.write fixture directory;
  let workspace =
    Semantic.Workspace.make
      ~header_cache:(C_headers.Cache.create ())
      ~folders:[ directory ] ~analysed:[]
      (List.filter_map
         (fun ({ path; presence; text } : Fixture.file) ->
           if Fixture.is_open presence then
             Some
               ({ path = Path.join directory path; text }
                 : Semantic.Workspace.open_file)
           else None)
         fixture.files)
  in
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
  let diagnostics_of ({ path; _ } : Fixture.file) =
    match Semantic.Workspace.analysis workspace (Path.join directory path) with
    | Error failure -> failwith failure
    | Ok analysis ->
        List.map
          (fun ({ severity; location; message; _ } : Source.Diagnostic.t) ->
            let span =
              match location with
              | At span -> span
              | In_file ->
                  Source.Span.make Source.Offset.start_of_file
                    Source.Offset.start_of_file
            in
            ({ place = { path; span }; severity; message }
              : Name_checks.diagnostic))
          analysis.diagnostics
  in
  let diagnostics =
    List.concat_map
      (fun (file : Fixture.file) ->
        if is_clam file.path then diagnostics_of file else [])
      fixture.files
  in
  Name_checks.check fixture ~diagnostics (List.map query queries)
