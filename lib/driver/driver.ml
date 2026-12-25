module Module_id = Symbol.Module_id
module Ids = Map.Make (Module_id)

type source = {
  path : string;
  text : string;
  diagnostics : Source.Diagnostic.t list;
}

type 'a outcome = { sources : source list; output : 'a option }
type options = { include_paths : string list; defines : string list }
type failure = string

type file = {
  path : string;
  text : string;
  tree : Ast.file;
  origin : Symbol.Body_id.origin;
  names : Modules.t;
}

type analysis = {
  root : file;
  files : file list;
  diagnostics : Source.Diagnostic.t list;
  uses : Resolve.t;
  types : Interface.t;
  functions : Typed.fn list;
}

exception Failed of failure

type interface = { names : Modules.t; types : Interface.t }
(** A module as those that include it see it. *)

type state = {
  options : options;
  open_files : string String.Map.t;  (** the text of each, by its path *)
  mutable read : source list;  (** the last one first *)
  mutable interfaces : interface Ids.t;  (** of the modules read so far *)
  mutable trees : file list;  (** those of the modules read so far *)
  headers : C_headers.t;
}

(* The only one so far. *)
let target = Target.host

(* The module itself can be among those read, for one that includes it. What it
   declares is read again, so that its errors are found again. *)
let included_types st ~by =
  Ids.fold
    (fun _ (interface : interface) types ->
      Interface.union interface.types types)
    (Ids.remove by st.interfaces)
    (Interface.union (C_headers.types st.headers) (Interface.prelude target))

(* A path with symbolic links followed. The file itself need not exist, since one
   that is open in an editor may not be saved yet. *)
let canonical path =
  match Unix.realpath path with
  | path -> path
  | exception Unix.Unix_error (ENOENT, _, _) ->
      Filename.concat
        (Unix.realpath (Filename.dirname path))
        (Filename.basename path)

let canonical_opt path =
  match canonical path with
  | path -> Some path
  | exception Unix.Unix_error _ -> None

let open_text st path =
  if String.Map.is_empty st.open_files then None
  else
    canonical_opt path
    |> Option.and_then (fun path -> String.Map.find_opt path st.open_files)

let exists st path = Option.is_some (open_text st path) || Sys.file_exists path

type parsed = {
  path : string;
  text : string;
  file : Ast.file;
  parse_diagnostics : Source.Diagnostic.t list;
}

let read st path =
  match open_text st path with
  | Some text -> text
  | None -> In_channel.with_open_bin path In_channel.input_all

let parse st path =
  let text = read st path in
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

let implementation_of base = Format.asprintf "%s.clm" base
let interface_of base = Format.asprintf "%s.clmi" base

let origin_of path : Symbol.Body_id.origin =
  if Filename.check_suffix path ".clmi" then Interface else Implementation

let file_of ({ path; text; file; _ } : parsed) names =
  { path; text; tree = file; origin = origin_of path; names }

(* The module of a file, by the path without the extension. *)
let id_of path = Module_id.of_path (Filename.remove_extension (canonical path))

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

(* Where the C compiler looks for headers, which it prints between two lines. *)
let header_directories =
  lazy
    (let ((_, _, errors) as channels) =
       Unix.open_process_args_full "cc"
         [| "cc"; "-E"; "-v"; "-xc"; "/dev/null" |]
         (Unix.environment ())
     in
     let output = In_channel.input_all errors in
     ignore (Unix.close_process_full channels);
     let rec from_start = function
       | [] -> []
       | line :: rest when String.starts_with ~prefix:"#include <" line ->
           directories rest
       | _ :: rest -> from_start rest
     and directories = function
       | line :: rest when String.starts_with ~prefix:" " line ->
           String.trim line :: directories rest
       | _ -> []
     in
     from_start (String.split_on_char '\n' output)
     |> List.filter Sys.file_exists)

let header_configuration st : C_headers.configuration =
  let { include_paths; defines } = st.options in
  { include_paths; system_paths = Lazy.force header_directories; defines }

let include_headers st ~from names =
  match
    C_headers.import st.headers (header_configuration st)
      ~directory:(Filename.dirname from) names
  with
  | Ok module_ -> Modules.Included module_
  | Error errors -> Modules.Headers_failed errors

(* [including] is the modules being read, the innermost first. *)
let rec include_ st ~including ~from :
    Modules.file -> Modules.t Modules.included = function
  | Module name -> include_module st ~including ~from name
  | Headers names -> include_headers st ~from names

and include_module st ~including ~from name =
  let base = beside from name in
  match
    List.find_opt (exists st) [ interface_of base; implementation_of base ]
  with
  | None -> Modules.Not_found
  | Some path -> (
      let id = id_of path in
      match Ids.find_opt id st.interfaces with
      | _ when List.exists (Module_id.equal id) including ->
          Modules.Cycle (cycle_to id including)
      | Some interface -> Modules.Included interface.names
      | None -> Modules.Included (read_interface st ~including id path).names)

(* A module as others see it: its [.clmi], or its [.clm] when it has none. *)
and read_interface st ~including id path =
  let parsed = parse st path in
  let include_ = include_ st ~including:(id :: including) ~from:path in
  let names, name_diagnostics =
    if Filename.check_suffix path ".clmi" then
      Modules.of_interface id ~include_ parsed.file
    else Modules.of_implementation id ~interface:None ~include_ parsed.file
  in
  let types, type_diagnostics =
    Interface.read target names (origin_of path) ~declared:Interface.empty
      ~included:(included_types st ~by:id) ~constant:(Check.constant target)
      parsed.file
  in
  finish st parsed (name_diagnostics @ type_diagnostics);
  st.trees <- file_of parsed names :: st.trees;
  let interface = { names; types } in
  st.interfaces <- Ids.add id interface st.interfaces;
  interface

let own_interface st id path =
  let path = interface_of (Filename.remove_extension path) in
  match (exists st path, Ids.find_opt id st.interfaces) with
  | false, _ -> None
  | true, Some interface -> Some interface
  | true, None -> Some (read_interface st ~including:[] id path)

(* A module with its names resolved. *)
type resolved = {
  parsed : parsed;
  names : Modules.t;
  uses : Resolve.t;
  types : Interface.t;  (** its own and those of the modules read so far *)
  diagnostics : Source.Diagnostic.t list;
}

let require_implementation path =
  if not (Filename.check_suffix path ".clm") then
    raise (Failed (Format.asprintf "`%s` is not a `.clm` file" path))

let resolve_module st path =
  require_implementation path;
  let id = id_of path in
  let interface = own_interface st id path in
  let parsed = parse st path in
  let include_ = include_ st ~including:[ id ] ~from:path in
  let names, name_diagnostics =
    Modules.of_implementation id
      ~interface:(Option.map (fun (i : interface) -> i.names) interface)
      ~include_ parsed.file
  in
  let declared =
    Option.fold ~none:Interface.empty
      ~some:(fun (i : interface) -> i.types)
      interface
  in
  let included = included_types st ~by:id in
  let types, type_diagnostics =
    Interface.read target names Implementation ~declared ~included
      ~constant:(Check.constant target) parsed.file
  in
  let uses, use_diagnostics = Resolve.run names parsed.file in
  {
    parsed;
    names;
    uses;
    types = Interface.union types included;
    diagnostics = name_diagnostics @ type_diagnostics @ use_diagnostics;
  }

type checked = { module_ : resolved; typed : Typed.t }

let check_module st path =
  let module_ = resolve_module st path in
  let typed, diagnostics =
    Check.run target module_.names ~resolved:module_.uses
      ~interface:module_.types module_.parsed.file
  in
  finish st module_.parsed (module_.diagnostics @ diagnostics);
  { module_; typed }

let has_errors st =
  st.read
  |> List.exists (fun (s : source) ->
      List.exists Source.Diagnostic.is_error s.diagnostics)

let outcome st output =
  {
    sources = List.rev st.read;
    output = (if has_errors st then None else output);
  }

(* A failure outside the language, as a result. *)
let catching f =
  match f () with
  | result -> Ok result
  | exception Failed message -> Error message
  | exception Sys_error message -> Error message
  | exception Unix.Unix_error (error, _, file) ->
      Error (Format.asprintf "%s: %s" file (Unix.error_message error))

let with_state options ~open_files f =
  let st =
    {
      options;
      open_files;
      read = [];
      interfaces = Ids.empty;
      trees = [];
      headers = C_headers.create ();
    }
  in
  catching @@ fun () -> f st

let start options f =
  with_state options ~open_files:String.Map.empty @@ fun st ->
  let output = f st in
  outcome st output

let resolve options path =
  start options @@ fun st ->
  let { parsed; diagnostics; _ } = resolve_module st path in
  finish st parsed diagnostics;
  Some ()

let diagnostics_of st path =
  st.read
  |> List.find_opt (fun (s : source) -> String.equal s.path path)
  |> Option.fold ~none:[] ~some:(fun (s : source) -> s.diagnostics)

let analyse_implementation st path =
  let { module_ = { parsed; names; uses; types; _ }; typed } =
    check_module st path
  in
  let root = file_of parsed names in
  {
    root;
    files = root :: st.trees;
    diagnostics = diagnostics_of st path;
    uses;
    types;
    functions = typed.functions;
  }

let analyse_interface st path =
  let id = id_of path in
  let ({ types; _ } : interface) = read_interface st ~including:[] id path in
  match st.trees with
  | [] -> failwith "an interface that was read has no tree"
  | root :: _ ->
      {
        root;
        files = st.trees;
        diagnostics = diagnostics_of st path;
        uses = Resolve.empty;
        types = Interface.union types (included_types st ~by:id);
        functions = [];
      }

let analyse options ~open_files path =
  let open_files =
    open_files |> List.to_seq
    |> Seq.filter_map (fun (path, text) ->
        canonical_opt path |> Option.map (fun path -> (path, text)))
    |> String.Map.of_seq
  in
  with_state options ~open_files @@ fun st ->
  match origin_of path with
  | Interface -> analyse_interface st path
  | Implementation -> analyse_implementation st path

let entry_error ?notes st (parsed : parsed) message =
  finish st parsed [ Source.Diagnostic.file_error ?notes message ];
  None

(* A module becomes one C file, which includes all the headers that it uses. *)
let checked_headers st { module_; _ } (core : Core.t) =
  match core.headers with
  | [] -> Some core
  | headers -> (
      match
        C_headers.combine (header_configuration st) ~root:(Sys.getcwd ())
          headers
      with
      | Ok () -> Some core
      | Error reasons ->
          entry_error st module_.parsed
            ~notes:
              (List.map (fun reason -> Source.Diagnostic.Note reason) reasons)
            "the C headers that this module uses conflict")

let generate st path =
  let checked = check_module st path in
  if has_errors st then None
  else
    let { path; text; _ } = checked.module_.parsed in
    Lower.run ~interface:checked.module_.types ~file:path ~text checked.typed
    |> checked_headers st checked
    |> Option.map (fun core -> (checked, core))

let check options path =
  start options @@ fun st -> generate st path |> Option.map ignore

type main = { symbol : Symbol.t; parameters : C_backend.parameters }

let main_parameters : Ty.t list -> C_backend.parameters option = function
  | [] -> Some No_parameters
  | [
      Slice
        {
          ty = Pointer { ty = Integer (Plain_char _); qualifiers = pointee };
          qualifiers = element;
        };
    ]
    when pointee = Ty.unqualified && element = Ty.unqualified ->
      Some Arguments
  | _ -> None

(* The program's `main`. *)
let entry_point st { module_ = { names; types; parsed; _ }; _ } =
  match Modules.find "main" names with
  | Some (Known { symbol; _ }) -> (
      let parameters =
        match Symbol.Map.find_opt symbol types.values with
        | Some
            {
              kind = Function { params; result = Integer ty; _ };
              linkage = Native;
            }
          when Integer.equal ty Integer.int ->
            main_parameters params
        | _ -> None
      in
      match parameters with
      | Some parameters -> Some { symbol; parameters }
      | None ->
          entry_error st parsed
            ~notes:[ Note "expected `int()` or `int(char*[] args)`" ]
            "`main` function has the wrong type")
  | Some (Unknown | Not_implemented _) | None ->
      entry_error st parsed "`main` function not found"

(* One module compiled *)

type role = Module | Root
type compiled = { c : string; files : string list }

let files_read st =
  List.map (fun (s : source) -> s.path) st.read @ C_headers.files st.headers

(* The C at the end of the module's. *)
let role_text st checked = function
  | Module -> Some ""
  | Root ->
      entry_point st checked
      |> Option.map (fun { symbol; parameters } ->
          C_backend.entry_point ~main:symbol parameters)

let compile options role path =
  start options @@ fun st ->
  generate st path
  |> Option.and_then (fun (checked, core) ->
      role_text st checked role
      |> Option.map (fun rest ->
          let c = C_backend.emit ~root:(Sys.getcwd ()) core ^ rest in
          { c; files = files_read st }))

let runtime = C_backend.runtime target
let header = C_backend.header

(* The modules of a program *)

type scanned = { implementation : Path.t; interfaces : Path.t list }

let module_without_code base =
  raise
    (Failed
       (Format.asprintf "cannot find `%s` to compile for `%s`"
          (implementation_of base) (interface_of base)))

(* The paths of the modules a file includes, each without its extension. *)
let included_by st path =
  Ast.File.decls (parse st path).file
  |> List.filter_map Modules.included_module
  |> List.map (beside path)

let require_code base =
  if
    Sys.file_exists (interface_of base)
    && not (Sys.file_exists (implementation_of base))
  then module_without_code base

(* What those that include a module read. One that is not there is an error for
   the compiler to report. *)
let interface_file base =
  List.find_opt Sys.file_exists [ interface_of base; implementation_of base ]

let scan_module st base =
  let own_interface = List.filter Sys.file_exists [ interface_of base ] in
  let included =
    own_interface @ [ implementation_of base ]
    |> List.concat_map (included_by st)
    |> List.filter (fun base -> Option.is_some (interface_file base))
  in
  let interfaces =
    own_interface @ List.filter_map interface_file included
    |> List.sort_uniq String.compare
    |> List.map Path.of_string
  in
  let implementation = Path.of_string (implementation_of base) in
  ({ implementation; interfaces }, included)

let scan path =
  let path = Path.to_string path in
  with_state { include_paths = []; defines = [] } ~open_files:String.Map.empty
  @@ fun st ->
  require_implementation path;
  let rec visit (seen, modules) base =
    require_code base;
    let id = id_of (implementation_of base) in
    if Ids.mem id seen then (seen, modules)
    else
      let module_, included = scan_module st base in
      List.fold ~init:(Ids.add id () seen, module_ :: modules) visit included
  in
  let _, modules = visit (Ids.empty, []) (Filename.remove_extension path) in
  List.rev modules
