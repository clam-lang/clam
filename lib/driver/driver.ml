module Module_id = Symbol.Module_id
module Ids = Map.Make (Module_id)

type source = {
  path : string;
  text : string;
  diagnostics : Source.Diagnostic.t list;
}

type 'a outcome = { sources : source list; output : 'a option }

type options = {
  include_paths : string list;
  defines : string list;
  library_paths : string list;
  libraries : string list;
}

type failure = string

exception Failed of failure

type interface = { names : Modules.t; types : Interface.t }
(** A module as those that include it see it. *)

type state = {
  options : options;
  mutable read : source list;  (** the last one first *)
  mutable interfaces : interface Ids.t;  (** of the modules read so far *)
  mutable files : string Ids.t;
      (** the path of each included module, without its extension *)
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

let origin_of path : Symbol.Body_id.origin =
  if Filename.check_suffix path ".c6i" then Interface else Implementation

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
  let { include_paths; defines; _ } = st.options in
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
    List.find_opt Sys.file_exists [ interface_of base; implementation_of base ]
  with
  | None -> Modules.Not_found
  | Some path -> (
      let id = id_of path in
      match Ids.find_opt id st.interfaces with
      | _ when List.exists (Module_id.equal id) including ->
          Modules.Cycle (cycle_to id including)
      | Some interface -> Modules.Included interface.names
      | None ->
          st.files <- Ids.add id base st.files;
          Modules.Included (read_interface st ~including id path).names)

(* A module as others see it: its [.c6i], or its [.c6] when it has none. *)
and read_interface st ~including id path =
  let parsed = parse path in
  let include_ = include_ st ~including:(id :: including) ~from:path in
  let names, name_diagnostics =
    if Filename.check_suffix path ".c6i" then
      Modules.of_interface id ~include_ parsed.file
    else Modules.of_implementation id ~interface:None ~include_ parsed.file
  in
  let types, type_diagnostics =
    Interface.read target names (origin_of path) ~declared:Interface.empty
      ~included:(included_types st ~by:id) ~constant:(Check.constant target)
      parsed.file
  in
  finish st parsed (name_diagnostics @ type_diagnostics);
  let interface = { names; types } in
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
  types : Interface.t;  (** its own and those of the modules read so far *)
  diagnostics : Source.Diagnostic.t list;
}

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

let start options f =
  let st =
    {
      options;
      read = [];
      interfaces = Ids.empty;
      files = Ids.empty;
      headers = C_headers.create ();
    }
  in
  match f st with
  | output -> Ok (outcome st output)
  | exception Failed message -> Error message
  | exception Sys_error message -> Error message
  | exception Unix.Unix_error (error, _, file) ->
      Error (Format.asprintf "%s: %s" file (Unix.error_message error))

let resolve options path =
  start options @@ fun st ->
  let { parsed; diagnostics; _ } = resolve_module st path in
  finish st parsed diagnostics;
  Some ()

let entry_error st (parsed : parsed) message =
  finish st parsed [ Source.Diagnostic.file_error message ];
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
          Format.asprintf
            "the C headers that a module uses must not conflict: %s"
            (String.concat "; " reasons)
          |> entry_error st module_.parsed)

let generate st ({ module_; typed } as checked) =
  let { path; text; _ } = module_.parsed in
  Lower.run ~interface:module_.types ~file:path ~text typed
  |> checked_headers st checked

let check options path =
  start options @@ fun st ->
  let checked = check_module st path in
  if has_errors st then None else generate st checked |> Option.map ignore

(* The program *)

let module_without_code base =
  raise
    (Failed
       (Format.asprintf "there is no `%s` to compile for `%s`"
          (implementation_of base) (interface_of base)))

(* Check each included module that is not checked yet, which can find more of
   them. The program's root is in [checked] from the start, as a module it
   includes can include its interface. *)
let rec check_included st checked =
  match
    Ids.bindings st.files
    |> List.find_opt (fun (id, _) -> not (Ids.mem id checked))
  with
  | None -> checked
  | Some (id, base) ->
      let path = implementation_of base in
      if not (Sys.file_exists path) then module_without_code base;
      check_included st (Ids.add id (check_module st path) checked)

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
            "`main` must be a function of type `int()` or `int(char*[] args)`")
  | Some (Unknown | Not_implemented _) | None ->
      entry_error st parsed "a program must have a `main` function"

let write path text =
  Out_channel.with_open_bin path (fun channel ->
      Out_channel.output_string channel text)

let remove_directory directory =
  Sys.readdir directory
  |> Array.iter (fun name -> Sys.remove (Filename.concat directory name));
  Sys.rmdir directory

let in_temporary_directory f =
  let directory = Filename.temp_dir "c6c" "" in
  Fun.protect ~finally:(fun () -> remove_directory directory) @@ fun () ->
  f directory

(* Run a program with this one's input and output, and wait for it. *)
let execute program args =
  let argv = Array.of_list (program :: args) in
  let pid =
    Unix.create_process program argv Unix.stdin Unix.stdout Unix.stderr
  in
  let _, status = Unix.waitpid [] pid in
  status

let run_c_compiler { include_paths; library_paths; libraries; defines = _ }
    ~output files =
  let each flag values = List.map (Format.asprintf "%s%s" flag) values in
  let options =
    each "-I" include_paths @ files @ each "-L" library_paths
    @ each "-l" libraries
  in
  match
    execute "cc" (C_backend.compiler_flags @ [ "-o"; output ] @ options)
  with
  | WEXITED 0 -> ()
  | WEXITED _ | WSIGNALED _ | WSTOPPED _ ->
      raise (Failed "the C compiler could not build the program")

let link options sources ~output =
  in_temporary_directory @@ fun directory ->
  sources
  |> List.mapi (fun i text ->
      let path = Filename.concat directory (Format.asprintf "%d.c" i) in
      write path text;
      path)
  |> run_c_compiler options ~output

let emit core = C_backend.emit ~root:(Sys.getcwd ()) core

(* The C sources of the program whose root is [path], or [None] when one of its
   modules has an error. *)
let program st path =
  let root_id = id_of path in
  let root = check_module st path in
  let checked = check_included st (Ids.singleton root_id root) in
  if has_errors st then None
  else
    let included =
      Ids.remove root_id checked |> Ids.bindings
      |> List.filter_map (fun (_, module_) -> generate st module_)
    in
    match (generate st root, entry_point st root) with
    | Some core, Some { symbol; parameters } when not (has_errors st) ->
        let root = emit core ^ C_backend.entry_point ~main:symbol parameters in
        Some (C_backend.runtime target :: root :: List.map emit included)
    | Some _, Some _ | None, _ | _, None -> None

let build options path ~output =
  start options @@ fun st ->
  program st path |> Option.map (link options ~output)

(* As a shell reports it. *)
let exit_status : Unix.process_status -> int = function
  | WEXITED status -> status
  | WSIGNALED signal | WSTOPPED signal -> 128 + Sys.signal_to_int signal

let link_and_execute options sources =
  in_temporary_directory @@ fun directory ->
  let program = Filename.concat directory "program" in
  link options sources ~output:program;
  execute program [] |> exit_status

let run options path =
  start options @@ fun st ->
  program st path |> Option.map (link_and_execute options)
