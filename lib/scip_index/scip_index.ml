(* [path] from [root], or the whole path if [root] does not hold it, as for a C
   header. *)
let from_root ~root path =
  Path.strip_prefix ~prefix:root path |> Option.value ~default:path

(* A name in backticks, with each backtick in it doubled, as the grammar of
   SCIP's symbols has it. *)
let escaped name =
  "`" ^ String.concat "``" (String.split_on_char '`' name) ^ "`"

let symbol ~root : Semantic.Moniker.t -> string = function
  | Global places ->
      let descriptor ({ path; start } : Semantic.Identity.place) =
        Format.asprintf "%s/%s."
          (escaped (Path.to_string (from_root ~root path)))
          (escaped (string_of_int (Source.Offset.to_int start)))
      in
      "clam . . . " ^ String.concat "" (List.map descriptor places)
  | Local number -> Format.asprintf "local %d" number

let role_bits : Semantic.Identity.role -> int32 = function
  | Defines -> 0x1l
  | Declares -> 0x40l
  | Uses -> 0l

(* A name is on one line, so its range is the line and the bytes where it starts
   and stops, from 0. *)
let range lines ({ start; stop } : Source.Span.t) =
  let ({ line; column } : Source.Lines.position) =
    Source.Lines.position lines start
  in
  let stop = Source.Lines.position lines stop in
  Scip_proto.Single_line_range
    (Scip_proto.make_single_line_range
       ~line:(Int32.of_int (line - 1))
       ~start_character:(Int32.of_int (column - 1))
       ~end_character:(Int32.of_int (stop.column - 1))
       ())

let occurrence ~root lines ({ span; role; moniker; _ } : Semantic.Occurrences.t)
    =
  Scip_proto.make_occurrence ~typed_range:(range lines span)
    ~symbol:(symbol ~root moniker) ~symbol_roles:(role_bits role) ()

module Moniker_map = Map.Make (Semantic.Moniker)

(* What the document says of a symbol: its summary, and where it is defined if
   that is another symbol. *)
let information ~root workspace analysis
    ({ referent; moniker; defined_by; _ } : Semantic.Occurrences.t) =
  Scip_proto.make_symbol_information ~symbol:(symbol ~root moniker)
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

let document ~root workspace ({ path; text } : Semantic.Workspace.open_file) =
  let lines = Source.Lines.of_text text in
  let occurrences = Semantic.Occurrences.in_file workspace path in
  Scip_proto.make_document ~language:"clam"
    ~relative_path:
      (Path.to_string
         (from_root ~root (Semantic.Workspace.canonical workspace path)))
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

let index ~root workspace =
  let root = Fs.canonicalize root in
  Scip_proto.make_index
    ~metadata:
      (Scip_proto.make_metadata
         ~tool_info:(Scip_proto.make_tool_info ~name:"clam-scip" ())
         ~project_root:(file_uri root) ~text_document_encoding:Utf8 ())
    ~documents:
      (List.map (document ~root workspace)
         (Semantic.Workspace.module_files workspace))
    ()

let encode index =
  let encoder = Pbrt.Encoder.create () in
  Scip_proto.encode_pb_index index encoder;
  Pbrt.Encoder.to_string encoder
