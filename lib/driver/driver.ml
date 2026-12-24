module Module_id = Symbol.Module_id
module Ids = Map.Make (Module_id)

type source = {
  path : string;
  text : string;
  diagnostics : Source.Diagnostic.t list;
}

type 'a outcome = { sources : source list; output : 'a option }
type failure = string

exception Failed of failure

type interface = { names : Modules.t; values : Interface.t }
(** A module as those that include it see it. *)

type state = {
  mutable read : source list;  (** the last one first *)
  mutable interfaces : interface Ids.t;  (** of the modules read so far *)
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

(* A file can be read twice, for its interface and then to be compiled, which
   finds everything the first reading did. *)
let finish st { path; text; parse_diagnostics; _ } diagnostics =
  let diagnostics =
    Source.Diagnostic.sort_by_position (parse_diagnostics @ diagnostics)
  in
  let others =
    st.read |> List.filter (fun (s : source) -> not (String.equal s.path path))
  in
  st.read <- { path; text; diagnostics } :: others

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
      | Some interface -> Modules.Included interface.names
      | None -> Modules.Included (read_interface st ~including id path).names)

(* A module as others see it: its [.c6i], or its [.c6] when it has none. *)
and read_interface st ~including id path =
  let parsed = parse path in
  let include_ = include_ st ~including:(id :: including) ~from:path in
  let names, name_diagnostics =
    if Filename.check_suffix path ".c6i" then
      Modules.of_interface id ~include_ parsed.file
    else Modules.of_implementation id ~interface:None ~include_ parsed.file
  in
  let values, type_diagnostics =
    Interface.read names ~declared:Interface.empty parsed.file
  in
  finish st parsed (name_diagnostics @ type_diagnostics);
  let interface = { names; values } in
  st.interfaces <- Ids.add id interface st.interfaces;
  interface

let own_interface st id path =
  let path = interface_of (Filename.remove_extension path) in
  match (Sys.file_exists path, Ids.find_opt id st.interfaces) with
  | false, _ -> None
  | true, Some interface -> Some interface
  | true, None -> Some (read_interface st ~including:[] id path)

(* A module with its names resolved. *)
type resolved = {
  parsed : parsed;
  names : Modules.t;
  uses : Resolve.t;
  values : Interface.t;  (** its own and those of the modules read so far *)
  diagnostics : Source.Diagnostic.t list;
}

let included_values st =
  Ids.fold
    (fun _ (interface : interface) values ->
      Interface.union interface.values values)
    st.interfaces Interface.empty

let require_implementation path =
  if not (Filename.check_suffix path ".c6") then
    raise (Failed (Format.asprintf "`%s` is not a `.c6` file" path))

let resolve_module st path =
  require_implementation path;
  let id = id_of path in
  let interface = own_interface st id path in
  let parsed = parse path in
  let include_ = include_ st ~including:[ id ] ~from:path in
  let names, name_diagnostics =
    Modules.of_implementation id
      ~interface:(Option.map (fun (i : interface) -> i.names) interface)
      ~include_ parsed.file
  in
  let declared =
    Option.fold ~none:Interface.empty
      ~some:(fun (i : interface) -> i.values)
      interface
  in
  let own_values, type_diagnostics =
    Interface.read names ~declared parsed.file
  in
  let uses, use_diagnostics = Resolve.run names parsed.file in
  {
    parsed;
    names;
    uses;
    values = Interface.union own_values (included_values st);
    diagnostics = name_diagnostics @ type_diagnostics @ use_diagnostics;
  }

let check_module st path =
  let module_ = resolve_module st path in
  let _, diagnostics =
    Check.run module_.names ~resolved:module_.uses ~values:module_.values
      module_.parsed.file
  in
  finish st module_.parsed (module_.diagnostics @ diagnostics)

let has_errors st =
  st.read
  |> List.exists (fun (s : source) ->
      List.exists Source.Diagnostic.is_error s.diagnostics)

let outcome st output =
  {
    sources = List.rev st.read;
    output = (if has_errors st then None else output);
  }

let start f =
  let st = { read = []; interfaces = Ids.empty } in
  match f st with
  | output -> Ok (outcome st output)
  | exception Failed message -> Error message
  | exception Sys_error message -> Error message
  | exception Unix.Unix_error (error, _, file) ->
      Error (Format.asprintf "%s: %s" file (Unix.error_message error))

let resolve path =
  start @@ fun st ->
  let { parsed; diagnostics; _ } = resolve_module st path in
  finish st parsed diagnostics;
  Some ()

let check path =
  start @@ fun st ->
  check_module st path;
  Some ()
