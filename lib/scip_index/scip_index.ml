(* [path] from [root], or the whole path if [root] does not hold it, as for a C
   header. *)
let from_root ~root path =
  Path.strip_prefix ~prefix:root path |> Option.value ~default:path

(* A name in backticks, with each backtick in it doubled, as the grammar of
   SCIP's symbols has it. It must have a character that a bare name cannot have,
   as the `.` of a path does. *)
let escaped name =
  "`" ^ String.concat "``" (String.split_on_char '`' name) ^ "`"

let symbol ~root : Semantic.Moniker.t -> string = function
  | Global places ->
      let descriptor ({ path; start } : Semantic.Identity.place) =
        Format.asprintf "%s/%d."
          (escaped (Path.to_string (from_root ~root path)))
          (Source.Offset.to_int start)
      in
      "clam . . . " ^ String.concat "" (List.map descriptor places)
  | Local number -> Format.asprintf "local %d" number

let role_bits : Semantic.Identity.role -> int32 = function
  | Defines -> 0x1l
  | Declares -> 0x40l
  | Uses -> 0l

(* The range of a name, by lines and bytes from 0. A name is on one line, but
   for one that a backslash and a newline splice, as `su\` and `m` on the next
   line. *)
let range lines ({ start; stop } : Source.Span.t) =
  let start = Source.Lines.position lines start in
  let stop = Source.Lines.position lines stop in
  let from_0 n = Int32.of_int (n - 1) in
  if start.line = stop.line then
    Scip_proto.Single_line_range
      (Scip_proto.make_single_line_range ~line:(from_0 start.line)
         ~start_character:(from_0 start.column)
         ~end_character:(from_0 stop.column) ())
  else
    Scip_proto.Multi_line_range
      (Scip_proto.make_multi_line_range ~start_line:(from_0 start.line)
         ~start_character:(from_0 start.column) ~end_line:(from_0 stop.line)
         ~end_character:(from_0 stop.column) ())

let occurrence ~root lines ({ span; role; moniker; _ } : Semantic.Occurrences.t)
    =
  Scip_proto.make_occurrence ~typed_range:(range lines span)
    ~symbol:(symbol ~root moniker) ~symbol_roles:(role_bits role) ()

module Moniker_map = Map.Make (Semantic.Moniker)

(* What the document says of a symbol: its summary, and where it is defined if
   that is another symbol. *)
let information ~root workspace analysis
    ({ word; referent; moniker; defined_by; _ } : Semantic.Occurrences.t) =
  Scip_proto.make_symbol_information ~symbol:(symbol ~root moniker)
    ~display_name:word
    ?signature_documentation:
      (Semantic.Summary.of_referent workspace analysis referent
      |> Option.map (fun text ->
          Scip_proto.make_signature ~language:"clam" ~text ()))
    ~relationships:
      (Option.to_list defined_by
      |> List.map (fun by ->
          Scip_proto.make_relationship ~symbol:(symbol ~root by)
            ~is_definition:true ()))
    ()

(* The symbols that the document defines, and the locals that are defined by
   another symbol, each once, from its first such name. *)
let symbols ~root workspace path occurrences =
  match Semantic.Workspace.analysis workspace path with
  | Error _ -> []
  | Ok analysis ->
      let described (found : Semantic.Occurrences.t) =
        match (found.role, found.defined_by) with
        | Defines, _ | (Declares | Uses), Some _ -> true
        | (Declares | Uses), None -> false
      in
      List.fold_left
        (fun symbols (found : Semantic.Occurrences.t) ->
          if described found && not (Moniker_map.mem found.moniker symbols) then
            Moniker_map.add found.moniker
              (information ~root workspace analysis found)
              symbols
          else symbols)
        Moniker_map.empty occurrences
      |> Moniker_map.bindings
      |> List.map (fun (_, information) -> information)

let document ~root workspace ~relative_path
    ({ path; text } : Semantic.Workspace.open_file) =
  let lines = Source.Lines.of_text text in
  let occurrences = Semantic.Occurrences.in_file workspace path in
  Scip_proto.make_document ~language:"clam"
    ~relative_path:(Path.to_string relative_path)
    ~occurrences:(List.map (occurrence ~root lines) occurrences)
    ~symbols:(symbols ~root workspace path occurrences)
    ~position_encoding:Utf8_code_unit_offset_from_line_start ()

(* A URI of the scheme `file`, with each byte of [path] that a URI cannot have
   as it is written as `%` and two hexadecimal digits. *)
let file_uri path =
  let is_kept = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '.' | '_' | '~' | '/' -> true
    | _ -> false
  in
  let buffer = Buffer.create 64 in
  Buffer.add_string buffer "file://";
  String.iter
    (fun c ->
      if is_kept c then Buffer.add_char buffer c
      else Buffer.add_string buffer (Printf.sprintf "%%%02X" (Char.code c)))
    (Path.to_string path);
  Buffer.contents buffer

type outcome = {
  index : Scip_proto.index;
  outside_root : Path.t list;
  not_checked : (Path.t * Driver.failure) list;
}

let index ~root workspace =
  let root = Fs.canonicalize root in
  let files = Semantic.Workspace.module_files workspace in
  let in_root (file : Semantic.Workspace.open_file) =
    Path.strip_prefix ~prefix:root
      (Semantic.Workspace.canonical workspace file.path)
  in
  let documents =
    List.filter_map
      (fun file ->
        in_root file
        |> Option.map (fun relative_path ->
            document ~root workspace ~relative_path file))
      files
  in
  let not_checked (file : Semantic.Workspace.open_file) =
    match Semantic.Workspace.analysis workspace file.path with
    | Ok _ -> None
    | Error failure -> Some (file.path, failure)
  in
  {
    index =
      Scip_proto.make_index
        ~metadata:
          (Scip_proto.make_metadata
             ~tool_info:(Scip_proto.make_tool_info ~name:"clam-scip" ())
             ~project_root:(file_uri root) ~text_document_encoding:Utf8 ())
        ~documents ();
    outside_root =
      List.filter_map
        (fun (file : Semantic.Workspace.open_file) ->
          match in_root file with Some _ -> None | None -> Some file.path)
        files;
    not_checked = List.filter_map not_checked files;
  }

let encode index =
  let encoder = Pbrt.Encoder.create () in
  Scip_proto.encode_pb_index index encoder;
  Pbrt.Encoder.to_string encoder
