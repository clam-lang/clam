module Module_id = Symbol.Module_id
module Ids = Map.Make (Module_id)

type source = {
  path : string;
  text : string;
  diagnostics : Source.Diagnostic.t list;
}

type state = {
  mutable sources : source list;  (** the last one first *)
  mutable interfaces : Modules.t Ids.t;  (** of the modules read so far *)
}

type parsed = {
  path : string;
  text : string;
  file : Ast.file;
  parse_diagnostics : Source.Diagnostic.t list;
}

let read path = In_channel.with_open_bin path In_channel.input_all

let parse path =
  let text = read path in
  let lexed = Lexer.run text in
  let tree, diagnostics = Parser.parse_file lexed.tokens in
  match Ast.file (Cst.Node.root tree) with
  | None -> failwith "the parser gave a tree that is not a file"
  | Some file ->
      { path; text; file; parse_diagnostics = lexed.diagnostics @ diagnostics }

let finish st { path; text; parse_diagnostics; _ } diagnostics =
  let diagnostics =
    Source.Diagnostic.sort_by_position (parse_diagnostics @ diagnostics)
  in
  st.sources <- { path; text; diagnostics } :: st.sources

let implementation_of base = Format.asprintf "%s.c6" base
let interface_of base = Format.asprintf "%s.c6i" base

(* The module of a file, by the path without the extension. *)
let id_of path =
  Module_id.of_path (Filename.remove_extension (Unix.realpath path))

(* From the first time a module is in the path of includes that led here, back
   to itself. *)
let cycle_to id including =
  let rec back = function
    | [] -> []
    | m :: _ when Module_id.equal m id -> [ m ]
    | m :: rest -> m :: back rest
  in
  List.rev (id :: back including)

(* A path from the directory of the file it is written in. *)
let beside from name =
  match Filename.dirname from with
  | "." -> name
  | directory -> Filename.concat directory name

(* [including] is the modules being read, the innermost first. *)
let rec include_ st ~including ~from name =
  let base = beside from name in
  match
    List.find_opt Sys.file_exists [ interface_of base; implementation_of base ]
  with
  | None -> Modules.Not_found
  | Some path -> (
      let id = id_of path in
      match Ids.find_opt id st.interfaces with
      | _ when List.exists (Module_id.equal id) including ->
          Modules.Cycle (cycle_to id including)
      | Some m -> Modules.Included m
      | None ->
          let m = read_interface st ~including id path in
          st.interfaces <- Ids.add id m st.interfaces;
          Modules.Included m)

(* A module as others see it: its [.c6i], or its [.c6] when it has none. *)
and read_interface st ~including id path =
  let parsed = parse path in
  let include_ = include_ st ~including:(id :: including) ~from:path in
  let m, diagnostics =
    if Filename.check_suffix path ".c6i" then
      Modules.of_interface id ~include_ parsed.file
    else Modules.of_implementation id ~interface:None ~include_ parsed.file
  in
  finish st parsed diagnostics;
  m

let own_interface st id path =
  let path = interface_of (Filename.remove_extension path) in
  if Sys.file_exists path then Some (read_interface st ~including:[] id path)
  else None

let resolve_module st path =
  let id = id_of path in
  let interface = own_interface st id path in
  let parsed = parse path in
  let include_ = include_ st ~including:[ id ] ~from:path in
  let m, module_diagnostics =
    Modules.of_implementation id ~interface ~include_ parsed.file
  in
  let _resolved, diagnostics = Resolve.run m parsed.file in
  finish st parsed (module_diagnostics @ diagnostics)

let resolve path =
  let st = { sources = []; interfaces = Ids.empty } in
  match resolve_module st path with
  | () -> Ok (List.rev st.sources)
  | exception Sys_error message -> Error message
  | exception Unix.Unix_error (error, _, file) ->
      Error (Format.asprintf "%s: %s" file (Unix.error_message error))
