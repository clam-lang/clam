module Types = Linol.Lsp.Types

type target = { path : Path.t; text : string; span : Source.Span.t }

let in_source ({ path; text; _ } : Driver.file) span = { path; text; span }

(* The start only, as a macro can declare a name that is not written there.
   [None] if the header has gone since it was read. *)
let in_header ({ file; offset } : C_include.place) =
  match Fs.read file with
  | text -> Some { path = file; text; span = Source.Span.make offset offset }
  | exception Sys_error _ -> None

let in_function (analysis : Driver.analysis) symbol =
  Resolve.definition_start symbol analysis.uses
  |> Option.and_then (fun start ->
      Cst.Node.token_at_offset start (Ast.syntax analysis.root.tree))
  |> Option.map (fun (at : Cst.Node.token) ->
      in_source analysis.root at.token.span)

(* The last declaration, as that is where a function that is declared first has
   its body. *)
let in_file symbol file =
  Declarations.in_file file |> List.rev
  |> List.find_map (fun (declared, (token : Token.t)) ->
      if Symbol.equal declared symbol then Some (in_source file token.span)
      else None)

(* The root comes first, so its own definitions are found before its
   interface's declarations. *)
let of_symbol (analysis : Driver.analysis) symbol =
  match in_function analysis symbol with
  | Some target -> Some target
  | None -> (
      match Symbol.Map.find_opt symbol analysis.header_places with
      | Some place -> in_header place
      | None -> List.find_map (in_file symbol) analysis.files)

let of_clam_module (analysis : Driver.analysis) module_ =
  analysis.files
  |> List.find_opt (fun (file : Driver.file) ->
      Symbol.Module_id.equal (Modules.id file.names) (Modules.id module_))
  |> Option.map (fun file -> in_source file (Source.Span.make 0 0))

let of_module analysis module_ =
  match Modules.header_files module_ with
  | [] -> of_clam_module analysis module_ |> Option.to_list
  | files -> List.filter_map (fun file -> in_header { file; offset = 0 }) files

let location encoding { path; text; span } =
  Types.Location.create
    ~uri:(Types.DocumentUri.of_path (Path.to_string path))
    ~range:(Text_pos.range (Text_pos.make encoding text) span)

let at (doc : Document.t) position =
  Result.to_option doc.analysis
  |> Option.and_then (fun analysis ->
      Cursor.at analysis (Text_pos.offset doc.positions position)
      |> Option.map (fun ({ subject; _ } : Cursor.t) ->
          match subject with
          | Symbol symbol -> of_symbol analysis symbol |> Option.to_list
          | Module module_ -> of_module analysis module_))
  |> Option.value ~default:[]
  |> List.map (location (Text_pos.encoding doc.positions))
