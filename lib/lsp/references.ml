module Types = Linol.Lsp.Types

(* Whether [text] has [word] in it, also inside a longer word. It costs the
   length of [text] times that of [word], which is that of a name. *)
let contains ~word text =
  let last = String.length text - String.length word in
  let rec from start =
    start <= last
    && (String.equal (String.sub text start (String.length word)) word
       || from (start + 1))
  in
  from 0

let is_skipped directory =
  String.starts_with ~prefix:"." directory
  || String.starts_with ~prefix:"_" directory

let is_module path =
  match Path.extension path with
  | Some ("clm" | "clmi") -> true
  | Some _ | None -> false

(* The open files with the text of the editor, and the modules in [folders] that
   are not open, with the text on disk. Each is there once, by its canonical
   path, and they are in the order of the paths. *)
let files ~folders (doc : Document.t) =
  let opened =
    List.fold_left
      (fun files ({ uri; _ } as file : Document.open_file) ->
        Path.Map.add (Document.canonical_path uri) file files)
      Path.Map.empty doc.open_files
  in
  let add_from_disk files path =
    match Fs.canonicalize_file_opt path with
    | Some canonical when not (Path.Map.mem canonical files) -> (
        match Fs.read canonical with
        | text ->
            let uri = Types.DocumentUri.of_path (Path.to_string canonical) in
            Path.Map.add canonical ({ uri; text } : Document.open_file) files
        | exception Sys_error _ -> files)
    | Some _ | None -> files
  in
  List.concat_map (Fs.files_under ~skip:is_skipped) folders
  |> List.filter is_module
  |> List.fold_left add_from_disk opened
  |> Path.Map.bindings

(* The names in [doc] that are spelled [word] and are the same as [wanted]. *)
let in_document ~include_declaration ~wanted word (doc : Document.t) =
  match doc.analysis with
  | Ok analysis ->
      let context = Identity.context doc in
      Semantic.Cursor.named analysis word
      |> List.filter (fun (named : Semantic.Cursor.t) ->
          Identity.same wanted
            (Identity.of_subject context analysis named.subject)
          && (include_declaration
             || not (Identity.is_declaration context analysis named)))
      |> List.map (fun ({ span; _ } : Semantic.Cursor.t) ->
          Types.Location.create ~uri:doc.uri
            ~range:(Text_pos.range doc.positions span))
  | Error _ -> []

let at ~folders ~include_declaration (doc : Document.t) position =
  match doc.analysis with
  | Ok analysis -> (
      let offset = Text_pos.offset doc.positions position in
      match
        ( Semantic.Cursor.at analysis offset,
          Semantic.Cursor.word_at analysis offset )
      with
      | Some cursor, Some word ->
          let wanted =
            Identity.of_subject (Identity.context doc) analysis cursor.subject
          in
          let own_path = Document.canonical_path doc.uri in
          let other (path, (file : Document.open_file)) =
            if Path.equal path own_path || not (contains ~word file.text) then
              None
            else
              Some
                (Document.analyse
                   (Text_pos.encoding doc.positions)
                   ~header_cache:doc.header_cache ~open_files:doc.open_files
                   file)
          in
          doc :: List.filter_map other (files ~folders doc)
          |> List.concat_map (in_document ~include_declaration ~wanted word)
      | Some _, None | None, _ -> [])
  | Error _ -> []
