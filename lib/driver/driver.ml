module Module_id = Symbol.Module_id
module Ids = Map.Make (Module_id)

type source = Sources.source = {
  path : Path.t;
  text : string;
  diagnostics : Source.Diagnostic.t list;
}

type 'a outcome = { sources : source list; output : 'a option }

type options = {
  project_root : Path.t;
  include_paths : Path.t list;
  defines : string list;
  verify : bool;
  constexpr_steps : int;
  constexpr_depth : int;
  line_directives : bool;
}

type failure = string

type file = {
  path : Path.t;
  text : string;
  tree : Ast.file;
  origin : Symbol.Body_id.origin;
  names : Modules.t;
  named : Named.t Lazy.t;
}

type analysis = {
  root : file;
  files : file list;
  loaded : Modules.Loaded.t;
  diagnostics : Source.Diagnostic.t list;
  types : Interface.t;
  locals : Ty.slot Symbol.Map.t;
  constants : Interface.constant Symbol.Map.t;
  structs : Ty.structs;
  header_places : C_headers.places Symbol.Map.t;
  headers_read : Path.t list;
}

exception Failed of failure

(* What one run of the driver has read so far. *)

module Artifact = Interface_artifact

type interface = {
  file : file;  (** the one that they read *)
  types : Interface.t;  (** its own *)
  externs : Externs.seen;
  constexpr : Artifact.constexpr;
  for_others : Check.lowered_functions Lazy.t;
      (** the functions of [constexpr], for the files that include the module *)
  fingerprint : Interface_artifact.Fingerprint.t option;
      (** of its artifact. The `.clm` of the module that is compiled has none,
          so a file that includes it is not kept. *)
}
(** A module as those that include it see it. *)

type parsed = {
  path : Path.t;
  text : string;
  file : Ast.file;
  parse_diagnostics : Source.Diagnostic.t list;
}

(* What the file of a module declares, with what its interface does. *)
type declared = {
  constexpr : Artifact.constexpr;
  parsed : parsed;
  names : Modules.t;
  noted_names : Modules.noted_name list;
      (** what [Modules] notes of the names outside of functions *)
  noted : Named.name list Lazy.t;
      (** what [Interface] notes of the names outside of functions *)
  own : Interface.t;  (** the types of what the file declares *)
  types : Interface.t;  (** its own and those of the modules that it reaches *)
  real : Ty.substitution option;  (** as in [Interface.file] *)
  applications : Interface.application list;  (** those in the file *)
  includes : Module_id.t list;
  externs : Externs.sources;
  reaches_error : bool;
      (** whether the file has an error, or what it includes has one *)
  diagnostics : Source.Diagnostic.t list;
}

type state = {
  options : options;
  project_root : Path.t;  (** without symbolic links *)
  open_files : string Path.Map.t;  (** the text of each, by its path *)
  compiled : Path.t;  (** the `.clm` or `.clmi` that the driver was given *)
  mutable read : Sources.t;
  mutable interfaces : interface Ids.t;  (** of the modules read so far *)
  mutable loaded : Modules.Loaded.t;
      (** the names of the files of [interfaces], which each phase is given *)
  mutable with_errors : Module_id.Set.t;
      (** those of [interfaces] that have an error, or reach one that has *)
  mutable implementations : declared Ids.t;
      (** the `.clm` of each module that was asked for behind its `.clmi` *)
  mutable header_imports : C_headers.header_module list Path.Map.t;
      (** of each file read so far *)
  known : Known_types.t;  (** of all modules and imports read so far *)
  mutable trees : file list;  (** those of the modules read so far *)
  mutable applications_read : (Path.t * Interface.application) list;
      (** those in every file read so far, by the file. The last one is first.
      *)
  mutable cycle_of_root : Module_id.t list option;
      (** found below an `#include` of the root, and not yet reported there *)
  headers : C_headers.t;
  store : Interface_artifact.Store.t option;
      (** the artifacts of the checks before, and where this one puts its own *)
}

(* The only one so far. *)
let target = Target.host

(* The imports of C headers that the file at [path] writes. *)
let header_imports_of st path =
  Path.Map.find_opt path st.header_imports |> Option.value ~default:[]

let record_header_import st path (import : C_headers.header_module) =
  st.header_imports <-
    Path.Map.add path (import :: header_imports_of st path) st.header_imports;
  Known_types.add_import st.known import

let reach_of st ~path modules : Known_types.reach =
  { imports = header_imports_of st path; includes = modules }

(* The types for the file at [path], which includes [modules]. It can name
   nothing but what it reaches: [modules], what they include, and so on, the C
   headers that the file and these modules import, and the prelude. What it
   reads must not depend on what else was read before it, such as a module that
   only its sibling includes, or a header that only its sibling imports
   ([Known_types]).

   The `.clm` of a module that has a `.clmi` is given only what it reaches
   ([Known_types.reached]). Its definitions are put in all of these, so they are
   not those of every module that was read:

     main.clm     includes m0, m1, m2 and so on, and has `m0::s::Key`
     m0.clmi      module s : Ord;
     m0.clm       module s = #include "key";       needs `key` and `m0`

   `main` is only checked against `m0.clmi`, and `Mono` then follows its
   `m0::s::Key` to `key::Key`. *)
let types_for_file st ~path modules =
  Known_types.of_file st.known (reach_of st ~path modules)

let add_interface st id ~(file : file) ~includes ~types ~externs ~constexpr
    ~fingerprint =
  let for_others =
    lazy
      (Check.for_others constexpr.Artifact.checked
         { path = file.path; text = file.text }
         (Known_types.of_module st.known id))
  in
  let interface =
    { file; types; externs; constexpr; for_others; fingerprint }
  in
  st.interfaces <- Ids.add id interface st.interfaces;
  st.loaded <- Modules.Loaded.add file.names st.loaded;
  Known_types.add_module st.known id types
    (reach_of st ~path:file.path includes);
  interface

(* The text that the editor has for a file, if it is open there. *)
let open_text st path =
  if Path.Map.is_empty st.open_files then None
  else
    Fs.canonicalize_file_opt path
    |> Option.and_then (fun path -> Path.Map.find_opt path st.open_files)

let exists st path = Option.is_some (open_text st path) || Fs.exists path

let read st path =
  match open_text st path with Some text -> text | None -> Fs.read path

let parse_text path text =
  let lexed = Lexer.run text in
  let tree, diagnostics = Parser.parse_file lexed.tokens in
  match Ast.file (Cst.Node.root tree) with
  | None -> failwith "the parser gave a tree that is not a file"
  | Some file ->
      { path; text; file; parse_diagnostics = lexed.diagnostics @ diagnostics }

let parse_file st path = parse_text path (read st path)

(* A file is read twice if its module has two ids, as when its [.clmi] is a
   symbolic link. What the last reading finds counts. *)
let with_parse_diagnostics { parse_diagnostics; _ } diagnostics =
  Source.Diagnostic.sort_by_position (parse_diagnostics @ diagnostics)

let record_diagnostics st ({ path; text; _ } as parsed) diagnostics =
  let diagnostics = with_parse_diagnostics parsed diagnostics in
  st.read <- Sources.record { path; text; diagnostics } st.read

let record_applications st path applications =
  st.applications_read <-
    List.rev_append
      (List.map (fun application -> (path, application)) applications)
      st.applications_read

(* The `.clmi` of a module, from the path of either of its files. *)
let interface_of = Path.with_extension "clmi"

let origin_of path : Symbol.Body_id.origin =
  match Path.extension path with
  | Some "clmi" -> Interface
  | Some _ | None -> Implementation

(* [noted] is what the phases after [Modules] noted of the names of the file,
   beside [noted_names], what [Modules] noted. *)
let with_noted_names ~noted_names noted =
  List.fold_left
    (fun names noted -> Named.add_noted_by_modules noted names)
    (Lazy.force noted) noted_names

let file_of ({ path; text; file; _ } : parsed) names ~noted_names noted =
  {
    path;
    text;
    tree = file;
    origin = origin_of path;
    names;
    named = lazy (Named.of_names (with_noted_names ~noted_names noted));
  }

(* The module of a file, by the path without the extension. It is from the
   project's root, so that the names in the C are the same wherever the project
   is, and whichever directory this runs in. *)
let id_of st path =
  Fs.canonicalize_file path |> Path.without_extension
  |> Module_id.of_file ~project_root:st.project_root

(* The modules whose interfaces are being read, each one included by the next:
   as a list for an error, and as a set to look in. *)
module Including = struct
  type t = { chain : Module_id.t list; ids : Module_id.Set.t }

  let empty = { chain = []; ids = Module_id.Set.empty }

  let add id { chain; ids } =
    { chain = id :: chain; ids = Module_id.Set.add id ids }

  let mem id { ids; _ } = Module_id.Set.mem id ids
end

(* The modules that include each other in a circle, for the error. Say `main`
   includes `x`, that includes `y`, and that includes `x` again. Then
   [including] is `y`, `x`, `main`, and the result is `x`, `y`, `x`: `main` is
   no part of it. *)
let cycle_to id (including : Including.t) =
  let rec back = function
    | [] -> []
    | m :: _ when Module_id.equal m id -> [ m ]
    | m :: rest -> m :: back rest
  in
  List.rev (id :: back including.chain)

(* [id] is one of [including], whose last is the module that is compiled, or one
   that it includes if it has a `.clmi`. *)
let cycle st id (including : Including.t) : Modules.t Modules.included =
  let ids = cycle_to id including in
  match List.rev including.chain with
  | root :: _ :: _ when Module_id.equal id root ->
      st.cycle_of_root <- Some ids;
      Leads_to_root
  | _ -> Cycle ids

(* For an include in the root, once everything below it has been read. *)
let cycle_or_included st names : Modules.t Modules.included =
  match st.cycle_of_root with
  | None -> Included names
  | Some ids ->
      st.cycle_of_root <- None;
      Cycle ids

let directory_of path = Path.parent path |> Option.value ~default:Path.here

(* What the C compiler says about itself when it reads an empty file. There is a
   list in it like this one:

     #include <...> search starts here:
      /usr/local/include
      /usr/include
     End of search list.

   It is in English, whatever the user's language. *)
let verbose_output () =
  match
    Process.read_errors (On_path "cc")
      [ "-E"; "-v"; "-xc"; "/dev/null" ]
      ~set:[ ("LC_ALL", "C") ]
  with
  | output, Exited 0 -> output
  | output, (Exited _ | Killed_by _) ->
      raise
        (Failed (Format.asprintf {|`cc -E -v` failed:
%s|} (String.trim output)))

(* The directories in that list: the lines after the one that starts it, which
   have a space before the path. [None] if there is no such line. *)
let listed_directories output =
  let rec from_start = function
    | [] -> None
    | line :: rest when String.starts_with ~prefix:"#include <" line ->
        Some (directories rest)
    | _ :: rest -> from_start rest
  and directories = function
    | line :: rest when String.starts_with ~prefix:" " line ->
        Path.of_string (String.trim line) :: directories rest
    | _ -> []
  in
  from_start (String.split_on_char '\n' output)

(* Where the C compiler looks for headers. *)
let header_directories =
  lazy
    (match listed_directories (verbose_output ()) with
    | Some directories -> List.filter Fs.exists directories
    | None ->
        raise (Failed "`cc -E -v` does not say where it looks for headers"))

let header_configuration st : C_headers.configuration =
  let { include_paths; defines; _ } = st.options in
  { include_paths; system_paths = Lazy.force header_directories; defines }

let importer st path : C_headers.importer =
  if Module_id.equal (id_of st path) (id_of st st.compiled) then Compiled_module
  else Other_module

let import_headers st ~from names =
  let imported =
    C_headers.import st.headers (header_configuration st) (importer st from)
      ~directory:(directory_of from) names
  in
  Result.iter (record_header_import st from) imported;
  imported

let included_headers :
    (C_headers.header_module, string list) result -> Modules.t Modules.included
    = function
  | Ok { names; _ } -> Included names
  | Error errors -> Headers_failed errors

(* What those that include a module read, if it is there: its [.clmi], or its
   [.clm] when it has none. [exists] says whether a file is there. *)
let interface_file_in ~exists implementation =
  List.find_opt exists [ interface_of implementation; implementation ]

let interface_file st implementation =
  interface_file_in ~exists:(exists st) implementation

(* The [.clm] of the module that [name] stands for in the file [from], which
   may not be there when the module has only a [.clmi]. [None] if there is
   neither file. With [-I lib -I std],

     #include "geo"         geo.clm beside [from]
     #include "<geo>"       lib/geo.clm, or std/geo.clm if lib has neither file *)
let module_of_include ~include_paths ~exists ~from (name : Modules.module_name)
    =
  let in_directory name directory =
    let implementation = Path.(directory / Format.asprintf "%s.clm" name) in
    Option.map
      (fun _ -> implementation)
      (interface_file_in ~exists implementation)
  in
  match name with
  | Beside name -> in_directory name (directory_of from)
  | In_include_paths name -> List.find_map (in_directory name) include_paths

let included_module st ~from name =
  module_of_include ~include_paths:st.options.include_paths ~exists:(exists st)
    ~from name

let included_files ~include_paths ~exists path text =
  Ast.File.decls (parse_text path text).file
  |> List.concat_map Modules.included_modules
  |> List.filter_map (fun ({ name; _ } : Modules.included_module) ->
      module_of_include ~include_paths ~exists ~from:path name
      |> Option.and_then (interface_file_in ~exists))

type include_ = { at : Source.Span.t; module_id : Module_id.t }

(* What a file includes, without what was not found, or is a cycle. [followed]
   is the modules that the includes of this file gave ([following_includes]). An
   include that [Modules] does not follow, as one in the body of a functor in a
   `.clmi`, which is an error, is left out also if another file read that
   module. *)
let includes_of st ({ path; file; _ } : parsed) ~followed =
  let found ({ name; at } : Modules.included_module) =
    included_module st ~from:path name
    |> Option.and_then (interface_file st)
    |> Option.map (id_of st)
    |> Option.and_then (fun module_id ->
        if Module_id.Set.mem module_id followed then Some { at; module_id }
        else None)
  in
  Ast.File.decls file
  |> List.concat_map Modules.included_modules
  |> List.filter_map found

let module_ids = List.map (fun { module_id; _ } -> module_id)

(* The `extern` declarations that a file sees. *)
let extern_sources st ~(interface : interface option) ~own includes :
    Externs.sources =
  let externs_of { at; module_id } =
    let ({ externs; _ } : interface) = Ids.find module_id st.interfaces in
    (at, externs)
  in
  {
    interface =
      Option.fold ~none:Symbol.Set.empty
        ~some:(fun ({ externs; _ } : interface) -> externs)
        interface;
    own;
    included = List.map externs_of includes;
  }

(* What an `#include` found, as the artifact of the file that has it notes it.
   [None] for what does not only depend on the file and what it reaches, as a
   cycle depends on where the check started, or for a module that has no
   artifact. A file with such an include is not kept. *)
let found_module st : Modules.t Modules.included -> Artifact.found option =
  function
  | Included names ->
      let module_id = Modules.id names in
      (Ids.find module_id st.interfaces).fingerprint
      |> Option.map (fun fingerprint : Artifact.found ->
          Module { module_id; fingerprint })
  | Not_found -> Some No_module
  | Cycle _ | Leads_to_root | Headers_failed _ -> None

type followed = {
  included : Modules.t Modules.included;
  found : Artifact.found option;
}
(** What following an `#include` gave, for the phases and for the artifact. *)

let artifact_options st : Artifact.options =
  {
    project_root = st.project_root;
    include_paths = st.options.include_paths;
    defines = st.options.defines;
    constexpr_steps = st.options.constexpr_steps;
    constexpr_depth = st.options.constexpr_depth;
  }

let same_written (a : Modules.file) (b : Modules.file) =
  match (a, b) with
  | Module (Beside a), Module (Beside b)
  | Module (In_include_paths a), Module (In_include_paths b) ->
      String.equal a b
  | Headers a, Headers b -> List.equal String.equal a b
  | Module (Beside _ | In_include_paths _), _ | Headers _, _ -> false

type followed_includes = {
  modules : Module_id.Set.t;  (** those of Clam that were found *)
  leads_to_root : bool;
      (** whether one leads back to the module that is compiled, which is an
          error that the root reports *)
  noted : Artifact.include_ list option;
      (** each include with what it found, in order, or [None] if one found
          something that cannot be kept *)
}
(** What all the includes of a file gave. *)

(* What `Modules` is told of an `#include`. A file of Clam is in the table that
   [st] has now, also if it was followed for the artifact before. *)
let found_by_include st (written : Modules.file) :
    Modules.t Modules.included -> Modules.found_module Modules.included =
  function
  | Included names ->
      Included
        (match written with
        | Module _ ->
            File_module { module_id = Modules.id names; loaded = st.loaded }
        | Headers _ -> C_module names)
  | Not_found -> Not_found
  | Cycle ids -> Cycle ids
  | Leads_to_root -> Leads_to_root
  | Headers_failed errors -> Headers_failed errors

(* [following_includes st ~earlier follow read] is what [read] gives when it
   follows each `#include` with [follow], and what these gave. [earlier] is what
   a look at the artifact before found for the first includes of the same text.
   Those are not followed again, as a cycle to the root is reported once
   only. *)
let following_includes st ~earlier follow read =
  let earlier = ref earlier in
  let modules = ref Module_id.Set.empty in
  let leads_to_root = ref false in
  let noted = ref (Some []) in
  let include_ written =
    let { included; found } =
      match !earlier with
      | [] -> follow written
      | (before, followed) :: rest ->
          if not (same_written before written) then
            failwith "a file follows other includes than its artifact notes";
          earlier := rest;
          followed
    in
    (match (written, included) with
    | Module _, Modules.Included names ->
        modules := Module_id.Set.add (Modules.id names) !modules
    | Module _, Leads_to_root -> leads_to_root := true
    | Module _, (Not_found | Cycle _ | Headers_failed _) | Headers _, _ -> ());
    (noted :=
       match (!noted, found) with
       | Some so_far, Some found -> Some ({ Artifact.written; found } :: so_far)
       | None, _ | _, None -> None);
    found_by_include st written included
  in
  let result = read include_ in
  ( result,
    {
      modules = !modules;
      leads_to_root = !leads_to_root;
      noted = Option.map List.rev !noted;
    } )

(* What the store has for a file that is still what its artifact was made
   from, or the includes that were followed to find that it is not, in order. *)
type looked_up =
  | Usable of Artifact.Store.entry
  | Not_usable of (Modules.file * followed) list

(* The inputs of the artifact of the file at [path], which those that include the
   module [id] read, or [None] if there is no store, or an include found what
   cannot be kept. *)
let artifact_inputs st id path ~text includes : Artifact.inputs option =
  match (st.store, includes) with
  | Some _, Some includes ->
      Some
        {
          text = Artifact.text_fingerprint text;
          options = artifact_options st;
          module_id = id;
          origin = origin_of path;
          includes;
        }
  | None, _ | Some _, None -> None

(* Puts the artifact made from [inputs] of the file at [path] in the store, with
   the [tree] of the file, if [inputs] are not [None]. Only then are the
   [contents] worked out, as a build has no use for the names in them. *)
let keep_artifact st path inputs ~tree contents =
  match (st.store, inputs) with
  | Some store, Some inputs ->
      Artifact.Store.add store
        (Fs.canonicalize_file path)
        { artifact = Artifact.make inputs (contents ()); tree }
  | None, _ | Some _, None -> ()

(* Whether [diagnostics], those of a file, have an error, or one of [modules],
   which it includes, reaches one. The errors of a module that the file does not
   reach must not count, as what is made of the file would then depend on its
   siblings, and on the order in which they are read:

     main.clm      module bad = #include "bad";      has an error
                   module good = #include "good";    its calls still run *)
let is_error_reached st modules diagnostics =
  List.exists Source.Diagnostic.is_error diagnostics
  || List.exists (fun id -> Module_id.Set.mem id st.with_errors) modules

let record_reached_error st id ~reaches_error =
  if reaches_error then st.with_errors <- Module_id.Set.add id st.with_errors

(* Notes a file that was read for an `#include`, with its diagnostics, the
   functors that it applies, and its tree. *)
let record_file st (file : file) ~diagnostics ~applications =
  st.read <-
    Sources.record { path = file.path; text = file.text; diagnostics } st.read;
  record_applications st file.path applications;
  st.trees <- file :: st.trees

let names_in_constexpr { Artifact.uses; checked } =
  Check.names checked @ Resolve.names uses

(* [use_artifact st id path ~text entry] notes the module of the artifact of
   [entry], as if the file at [path] had just been read. *)
let use_artifact st id path ~text ({ artifact; tree } : Artifact.Store.entry) =
  let {
    Artifact.names;
    types;
    names_outside_functions;
    applications;
    included_modules;
    externs;
    constexpr;
    diagnostics;
  } =
    artifact.contents
  in
  let file =
    {
      path;
      text;
      tree;
      origin = origin_of path;
      names;
      named =
        lazy
          (Named.of_names
             (names_in_constexpr constexpr @ names_outside_functions));
    }
  in
  record_file st file ~diagnostics ~applications;
  record_reached_error st id
    ~reaches_error:(is_error_reached st included_modules diagnostics);
  add_interface st id ~file ~includes:included_modules ~types ~externs
    ~constexpr ~fingerprint:(Some artifact.fingerprint)

let calls st ~reaches_error : Check.calls =
  if reaches_error then Skip
  else
    Run
      { steps = st.options.constexpr_steps; depth = st.options.constexpr_depth }

(* The `constexpr` functions of the modules that a file reaches, each of which was
   read before it. *)
let of_modules st : Check.of_modules =
 fun id ->
  match Ids.find_opt id st.interfaces with
  | Some { for_others; _ } -> Lazy.force for_others
  | None -> failwith "a function of a module that was not read"

(* The types of what the file declares, and its `constexpr` functions, in which
   [uses] has the names. A function is lowered where a constant calls it, which
   needs names and included modules without errors: [reaches_error] is whether
   they have one. *)
let read_types st { path; text; file; _ } names ~uses ~reaches_error ~interface
    ~included =
  let calls = calls st ~reaches_error in
  let (types, checked), type_diagnostics =
    Interface.read target ~loaded:st.loaded names (origin_of path) ~interface
      ~included
      ~checks:
        (Check.constexpr target ~loaded:st.loaded names ~resolved:uses ~calls
           ~of_modules:(of_modules st) { path; text } file)
      file
  in
  (types, { Artifact.uses; checked }, type_diagnostics)

(* The module that an `#include` in the file [from] stands for. [including] is
   the modules that are being read, the innermost first.

   These three functions call each other for as long as there is something to
   include:

     follow_include --> include_module --> read_interface
        ^                                        |
        +------- for each #include in it --------+

   [st.interfaces] ends this for a module that was read before, and [including]
   for one that is still being read, which is a cycle.

   A cycle is reported where it closes. If that is at the root, the module that
   is compiled, it is reported in the root instead, at the include that led
   there:

     lib.clm      module a = #include "a";          here, for `clamc lib.clm`
     a.clmi       module lib = #include "lib";      and here, for `clamc a.clm`

   Each module is compiled by itself, and then only has its own errors. So an
   error of `lib` that is in `a.clmi` would never be shown. *)
let rec follow_include st ~including ~from : Modules.file -> followed = function
  | Module name ->
      let included = include_module st ~including ~from name in
      { included; found = found_module st included }
  | Headers names ->
      let imported = import_headers st ~from names in
      {
        included = included_headers imported;
        found = Some (Headers (Artifact.Fingerprint.of_headers imported));
      }

and include_module st ~including ~from name =
  match
    included_module st ~from name |> Option.and_then (interface_file st)
  with
  | None -> Modules.Not_found
  | Some path -> (
      let id = id_of st path in
      match Ids.find_opt id st.interfaces with
      | _ when Module_id.equal id (id_of st from) -> Modules.Cycle [ id; id ]
      | _ when Including.mem id including -> cycle st id including
      | Some interface -> Modules.Included interface.file.names
      | None -> (
          let ({ file; _ } : interface) =
            read_interface st ~including id path
          in
          match including.chain with
          | [ _ ] -> cycle_or_included st file.names
          | [] | _ :: _ :: _ -> Modules.Included file.names))

(* A module as others see it, from its {!interface_file}: from its artifact in
   the store if the file is still what that was made from, or from its text. *)
and read_interface st ~including id path =
  let text = read st path in
  let including = Including.add id including in
  match stored_artifact st ~including id path ~text with
  | Usable entry -> use_artifact st id path ~text entry
  | Not_usable earlier -> make_artifact st ~including ~earlier id path ~text

(* The entry of the file at [path] in the store, if the file is still what its
   artifact was made from. Each include of it is followed to see that, and what
   was followed is given back when it is not the same, for [make_artifact]. *)
and stored_artifact st ~including id path ~text =
  let stored =
    Option.and_then
      (fun store -> Artifact.Store.find store (Fs.canonicalize_file path))
      st.store
  in
  match stored with
  | Some ({ artifact; _ } as entry)
    when Artifact.made_from artifact (artifact_options st) id (origin_of path)
           ~text ->
      let rec follow_all followed = function
        | [] -> Usable entry
        | ({ written; found } : Artifact.include_) :: rest -> (
            let now = follow_include st ~including ~from:path written in
            let followed = (written, now) :: followed in
            match now.found with
            | Some now when Artifact.found_equal now found ->
                follow_all followed rest
            | Some _ | None -> Not_usable (List.rev followed))
      in
      follow_all [] artifact.inputs.includes
  | Some _ | None -> Not_usable []

(* Parses the file at [path] from its [text], reads what it declares as those
   that include it see it, and keeps that in the store as its artifact. *)
and make_artifact st ~including ~earlier id path ~text =
  let parsed = parse_text path text in
  let ( ({ module_ = names; noted_names; diagnostics = name_diagnostics } :
          Modules.read),
        { modules = followed; leads_to_root; noted = found } ) =
    following_includes st ~earlier (follow_include st ~including ~from:path)
    @@ fun include_ ->
    match origin_of path with
    | Interface ->
        Modules.of_interface id ~loaded:st.loaded ~include_ parsed.file
    | Implementation ->
        Modules.of_implementation id ~interface:None ~loaded:st.loaded ~include_
          parsed.file
  in
  let includes = includes_of st parsed ~followed in
  let reaches_error diagnostics =
    leads_to_root || is_error_reached st (module_ids includes) diagnostics
  in
  let known_by_others = types_for_file st ~path (module_ids includes) in
  let uses, use_diagnostics =
    Resolve.constexpr_functions ~loaded:st.loaded names (origin_of path)
      parsed.file
  in
  let name_diagnostics = name_diagnostics @ use_diagnostics in
  let ( {
          Interface.own = types;
          included = _;
          real = _;
          externs;
          applications;
          noted;
        },
        constexpr,
        type_diagnostics ) =
    read_types st parsed names ~uses
      ~reaches_error:(reaches_error name_diagnostics)
      ~interface:None ~included:known_by_others
  in
  let inputs = artifact_inputs st id path ~text found in
  let sources = extern_sources st ~interface:None ~own:externs includes in
  let file =
    file_of parsed names ~noted_names
      (lazy (Lazy.force noted @ names_in_constexpr constexpr))
  in
  let interface =
    add_interface st id ~file ~includes:(module_ids includes) ~types
      ~externs:(Externs.seen sources) ~constexpr
      ~fingerprint:(Option.map Artifact.fingerprint inputs)
  in
  let extern_diagnostics =
    Externs.check
      ~known:(Known_types.of_module st.known id)
      ~known_by_others sources
  in
  let diagnostics =
    with_parse_diagnostics parsed
      (name_diagnostics @ type_diagnostics @ extern_diagnostics)
  in
  record_file st file ~diagnostics ~applications;
  record_reached_error st id ~reaches_error:(reaches_error diagnostics);
  keep_artifact st path inputs ~tree:parsed.file (fun () ->
      {
        names;
        types;
        names_outside_functions = with_noted_names ~noted_names noted;
        applications;
        included_modules = module_ids includes;
        externs = interface.externs;
        constexpr;
        diagnostics;
      });
  interface

(* The interface of the module that is compiled, if it has a `.clmi`. *)
let own_interface st id path =
  let path = interface_of path in
  if exists st path then
    Some (read_interface st ~including:Including.empty id path)
  else None

(* A module with its names resolved. *)
type resolved = {
  parsed : parsed;
  names : Modules.t;
  noted_names : Modules.noted_name list;
      (** what [Modules] notes of the names outside of functions *)
  noted : Named.name list Lazy.t;
      (** what [Interface] notes of the names outside of functions *)
  constexpr : Artifact.constexpr;  (** with the names of the whole file *)
  types : Interface.t;  (** its own and those of the modules that it reaches *)
  real : Ty.substitution option;  (** as in [Interface.file] *)
  applications : Interface.application list;
  externs : Externs.sources;
  diagnostics : Source.Diagnostic.t list;
}

let require_implementation path =
  match Path.extension path with
  | Some "clm" -> ()
  | Some _ | None ->
      raise (Failed (Format.asprintf "`%a` is not a `.clm` file" Path.pp path))

(* [resolve] is {!Resolve.run}, or {!Resolve.constexpr_functions} if the other
   functions are not read. *)
let read_implementation st id path ~(interface : interface option) ~resolve :
    declared =
  let parsed = parse_file st path in
  (* What it includes can include its interface, which was read before. If it has
     none, that would be this file, and a cycle. *)
  let including =
    if Option.is_some interface then Including.empty
    else Including.add id Including.empty
  in
  let ( ({ module_ = names; noted_names; diagnostics } : Modules.read),
        { modules = followed; leads_to_root; noted = _ } ) =
    following_includes st ~earlier:[] (follow_include st ~including ~from:path)
    @@ fun include_ ->
    Modules.of_implementation id
      ~interface:(Option.map (fun (i : interface) -> i.file.names) interface)
      ~loaded:st.loaded ~include_ parsed.file
  in
  let uses, use_diagnostics = resolve ~loaded:st.loaded names parsed.file in
  let name_diagnostics = diagnostics @ use_diagnostics in
  let includes = includes_of st parsed ~followed in
  let own_modules = if Option.is_some interface then [ id ] else [] in
  let reaches_error diagnostics =
    leads_to_root
    || is_error_reached st (own_modules @ module_ids includes) diagnostics
  in
  let own_interface, known_by_others =
    match interface with
    | None -> (None, types_for_file st ~path (module_ids includes))
    | Some ({ types; _ } : interface) ->
        ( Some types,
          Known_types.reached st.known
            (reach_of st ~path (id :: module_ids includes)) )
  in
  let ( { Interface.own; included; real; applications; externs; noted },
        constexpr,
        type_diagnostics ) =
    read_types st parsed names ~uses
      ~reaches_error:(reaches_error name_diagnostics)
      ~interface:own_interface ~included:known_by_others
  in
  record_applications st path applications;
  let types = Interface.union own included in
  let sources = extern_sources st ~interface ~own:externs includes in
  let extern_diagnostics =
    Externs.check ~known:types ~known_by_others sources
  in
  let diagnostics = name_diagnostics @ type_diagnostics @ extern_diagnostics in
  {
    parsed;
    names;
    noted_names;
    noted;
    own;
    types;
    real;
    constexpr;
    applications;
    includes = module_ids includes;
    externs = sources;
    reaches_error = reaches_error diagnostics;
    diagnostics;
  }

(* Takes a `.clm` up to where each name in it stands for something. Its own
   `.clmi` comes first, as the `.clm` must agree with it. *)
let resolve_module st path =
  require_implementation path;
  let id = id_of st path in
  let interface = own_interface st id path in
  let ({
         parsed;
         names;
         noted_names;
         noted;
         own;
         types;
         real;
         constexpr;
         applications;
         includes;
         externs;
         reaches_error;
         diagnostics;
       }
        : declared) =
    read_implementation st id path ~interface ~resolve:Resolve.run
  in
  (* Kept so that this file is not read again for a module that includes it, as
     what is found in its functions would be lost. *)
  if Option.is_none interface then begin
    record_reached_error st id ~reaches_error;
    ignore
      (add_interface st id
         ~file:(file_of parsed names ~noted_names noted)
         ~includes ~types:own ~externs:(Externs.seen externs) ~constexpr
         ~fingerprint:None
        : interface)
  end;
  {
    parsed;
    names;
    noted_names;
    noted;
    constexpr;
    types;
    real;
    applications;
    externs;
    diagnostics;
  }

type checked = { module_ : resolved; checked : Check.checked_module }

let source_of ({ path; text; _ } : parsed) : Check.source = { path; text }

let check_module st path =
  let module_ = resolve_module st path in
  let { Artifact.uses; checked = constexpr } = module_.constexpr in
  let checked =
    Check.run target ~loaded:st.loaded module_.names ~resolved:uses
      ~interface:module_.types ~real:module_.real ~constexpr
      ~of_modules:(of_modules st) (source_of module_.parsed) module_.parsed.file
  in
  record_diagnostics st module_.parsed
    (module_.diagnostics @ checked.diagnostics);
  { module_; checked }

let has_errors st = Sources.have_errors st.read

let outcome st output =
  {
    sources = Sources.in_order st.read;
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

let with_state ?header_cache ?interface_store (options : options) ~open_files
    ~compiled f =
  catching @@ fun () ->
  let project_root = Fs.canonicalize options.project_root in
  let st =
    {
      options;
      project_root;
      open_files;
      compiled;
      read = Sources.empty;
      interfaces = Ids.empty;
      loaded = Modules.Loaded.empty;
      with_errors = Module_id.Set.empty;
      implementations = Ids.empty;
      header_imports = Path.Map.empty;
      known = Known_types.create ~prelude:(Interface.prelude target);
      trees = [];
      applications_read = [];
      cycle_of_root = None;
      headers = C_headers.create ?cache:header_cache ~project_root ();
      store = interface_store;
    }
  in
  f st

let start options ~compiled f =
  with_state options ~open_files:Path.Map.empty ~compiled @@ fun st ->
  let output = f st in
  outcome st output

let parse options path =
  start options ~compiled:path @@ fun st ->
  record_diagnostics st (parse_file st path) [];
  Some ()

let resolve options path =
  start options ~compiled:path @@ fun st ->
  let ({ parsed; diagnostics; _ } : resolved) = resolve_module st path in
  record_diagnostics st parsed diagnostics;
  Some ()

let diagnostics_of st path =
  Sources.find path st.read
  |> Option.fold ~none:[] ~some:(fun (s : source) -> s.diagnostics)

let analyse_implementation st path =
  let {
    module_ =
      { parsed; names; noted_names; noted; constexpr = { uses; _ }; types; _ };
    checked = { typed; constants; diagnostics = _ };
  } =
    check_module st path
  in
  let root =
    file_of parsed names ~noted_names
      (lazy (Lazy.force noted @ typed.names @ Resolve.names uses))
  in
  {
    root;
    files = root :: st.trees;
    loaded = st.loaded;
    diagnostics = diagnostics_of st path;
    types;
    locals = typed.locals;
    constants;
    structs = typed.structs;
    header_places = C_headers.places st.headers;
    headers_read = C_headers.files st.headers;
  }

let analyse_interface st path =
  let id = id_of st path in
  let ({ constexpr = { checked; uses = _ }; _ } : interface) =
    read_interface st ~including:Including.empty id path
  in
  match st.trees with
  | [] -> failwith "an interface that was read has no tree"
  | root :: _ ->
      let types = Known_types.of_module st.known id in
      {
        root;
        files = st.trees;
        loaded = st.loaded;
        diagnostics = diagnostics_of st path;
        types;
        locals = Check.locals checked;
        constants = Check.constants checked;
        structs = types.structs;
        header_places = C_headers.places st.headers;
        headers_read = C_headers.files st.headers;
      }

let analyse ?header_cache ?interface_store options ~open_files path =
  let open_files =
    open_files |> List.to_seq
    |> Seq.filter_map (fun (path, text) ->
        Fs.canonicalize_file_opt path |> Option.map (fun path -> (path, text)))
    |> Path.Map.of_seq
  in
  with_state ?header_cache ?interface_store options ~open_files ~compiled:path
  @@ fun st ->
  match origin_of path with
  | Interface -> analyse_interface st path
  | Implementation -> analyse_implementation st path

(* For a file that is finished, whose other diagnostics stay. *)
let add_diagnostics_at st path diagnostics =
  st.read <- Sources.add_diagnostics path diagnostics st.read

let add_diagnostics st ({ path; _ } : parsed) diagnostics =
  add_diagnostics_at st path diagnostics

let file_error ?notes st parsed message =
  add_diagnostics st parsed [ Source.Diagnostic.file_error ?notes message ];
  None

(* The headers in the order that the C includes them, each as the compiled
   module wrote it. *)
let with_headers_for_c st (core : Core.t) =
  let headers =
    C_headers.in_reading_order st.headers core.headers
    |> List.map (C_headers.as_compiled_module_wrote st.headers)
  in
  { core with headers }

let id_of_struct : Aggregates.t -> Symbol.Body_id.t option = function
  | Adt { id; _ } | Declared { id; _ } | Incomplete (Adt id) -> Some id
  | Incomplete _ | Array _ | Slice _ | Aligned _ -> None

(* The C has no definition of its own for a struct of a header, so it includes one
   that has it. It can declare `struct point;` without that, but not a typedef. *)
let struct_with_header st (aggregate : Aggregates.t) =
  let id = id_of_struct aggregate in
  let is_typedef id =
    C_headers.struct_in_c st.headers id
    |> Option.and_then (fun ({ written; _ } : C_include.struct_) -> written)
    |> Option.exists (fun written -> not (C_include.has_tag written))
  in
  match aggregate with
  | Adt _ -> id
  | Declared _ | Incomplete _ ->
      Option.bind id (fun id -> if is_typedef id then Some id else None)
  | Array _ | Slice _ | Aligned _ -> None

(* The structs of headers that [core] needs, each with what has to be included for
   it. *)
let headers_of_structs st (core : Core.t) =
  let add (found, included) id =
    match C_headers.headers_with_struct st.headers id ~included with
    | None -> (found, included)
    | Some ({ headers; _ } as entity) ->
        ((id, entity) :: found, C_include.Set.add headers included)
  in
  let found, _ =
    Aggregates.in_definition_order core
    |> List.filter_map (struct_with_header st)
    |> List.fold
         ~init:([], C_include.Set.of_list (C_include.imports core.headers))
         add
  in
  List.rev found

let with_headers_of_structs st (core : Core.t) =
  if C_headers.have_been_read st.headers then
    let added =
      headers_of_structs st core |> List.map (fun (_, entity) -> entity)
    in
    let headers =
      C_headers.in_order_of_imports st.headers (core.headers @ added)
    in
    { core with headers }
  else core

(* The code of several applications, which is in one C file. *)
let together st path codes =
  let code = Mono.together path codes in
  { code with headers = C_headers.in_order_of_imports st.headers code.headers }

(* The structs of [core] that the [entity] of a header is there for. *)
let structs_of_entity st (core : Core.t) entity =
  let headers =
    List.filter
      (fun ({ use; _ } : C_include.entity) ->
        match use with Value _ -> true | Type _ -> false)
      core.headers
  in
  headers_of_structs st { core with headers }
  |> List.filter (fun (_, (other : C_include.entity)) -> other = entity)
  |> List.map (fun (id, _) -> id)
  |> Symbol.Body_id.Set.of_list

(* Where [core] first uses something of a header. Two headers can both have a
   function `size`, and Core does not tell those apart. *)
let use_of_header st (core : Core.t) ({ use; _ } as entity : C_include.entity) =
  let is_struct =
    let ids = structs_of_entity st core entity in
    fun aggregate ->
      struct_with_header st aggregate
      |> Option.exists (fun id -> Symbol.Body_id.Set.mem id ids)
  in
  let is_used : Aggregates.used -> bool = function
    | Type aggregate -> is_struct aggregate
    | Global
        (Header_function name | Header_variable { name; _ } | Header_macro name)
    | Called
        (Header_function name | Header_variable { name; _ } | Header_macro name)
      -> (
        match use with Value used -> String.equal name used | Type _ -> false)
    | Global (Native _ | C_symbol _) | Called (Native _ | C_symbol _) -> false
  in
  Aggregates.first_use is_used core

let headers_are_compatible st entities =
  C_headers.check_compatible (header_configuration st)
    ~root:(Fs.working_directory ()) entities

(* Two of the [entities] of a module whose headers cannot be in one C file, with
   the one that comes first in the C first. *)
let conflicting_entities st entities =
  let conflict entities =
    Result.is_error (headers_are_compatible st entities)
  in
  let of_import headers =
    List.filter
      (fun (entity : C_include.entity) ->
        C_include.equal entity.headers headers)
      entities
  in
  let rec first_conflict before = function
    | [] -> None
    | import :: rest -> (
        let own = of_import import in
        let is_against earlier = conflict (earlier @ own) in
        match List.rev before |> List.find_opt is_against with
        | Some earlier -> Some (earlier, own)
        | None -> first_conflict (own :: before) rest)
  in
  first_conflict [] (C_include.imports entities)
  |> Option.and_then (fun (earlier, later) ->
      match
        List.find_opt (fun entity -> conflict (earlier @ [ entity ])) later
      with
      | None -> None
      | Some later ->
          List.find_opt (fun entity -> conflict [ entity; later ]) earlier
          |> Option.map (fun earlier -> (earlier, later)))

(* Whether [ty] is one of the [structs], or an array of one, or leads to one
   through pointers. *)
let rec leads_to structs : Core.ty -> bool = function
  | Adt id -> Symbol.Body_id.Set.mem id structs
  | Pointer { pointee; _ } -> leads_to structs pointee
  | Array { element; _ } -> leads_to structs element
  | Slice _ as slice -> leads_to structs (Core_type.slice_element slice).ty
  | Integer _ | Floating _ | Bool | Void | Function_pointer _ | Abstract _ ->
      false

(* What a module that uses one of the [structs] has to be told of it. [lowered] is
   the module's Core before [Mono], which has a struct only if the interfaces show
   it. If they don't, it is behind a type that another module hides:

     lib.clmi     type Hidden;
     lib.clm      type Hidden = b::T;       `b.h` is behind `Hidden` of `lib` *)
type behind = Shown | Hidden_type of Symbol.t | Hidden_somewhere

let behind st ~lowered structs =
  let is_shown =
    Symbol.Body_id.Map.exists
      (fun id _ -> Symbol.Body_id.Set.mem id structs)
      lowered.Core.adts
  in
  if is_shown || Symbol.Body_id.Set.is_empty structs then Shown
  else
    let in_implementation (_, ({ types; _ } : declared)) =
      let { names = { type_of; _ }; _ } : Mono.Realized.t =
        Lower.realized types
      in
      Symbol.Map.bindings type_of
      |> List.find_opt (fun (_, { Core.ty; _ }) -> leads_to structs ty)
      |> Option.map (fun (symbol, _) -> symbol)
    in
    Ids.bindings st.implementations
    |> List.find_map in_implementation
    |> Option.fold ~none:Hidden_somewhere ~some:(fun symbol ->
        Hidden_type symbol)

(* The error for two headers that cannot be in one C file is at the use of the
   later one:

     error: the C headers `a.h` and `b.h` conflict
         ┌─ main.clm:6:5
       5 │      a::T t = { 300 };
         │      ---------------- `T` is from `a.h`
       6 │      b::T u = { 3 };
         │      ^^^^^^^^^^^^^^ `T` is from `b.h`
         = note: b.h:1: typedef redefinition ...  *)
let headers_conflict st { module_; _ } ~lowered core reasons =
  let notes = List.map (fun reason -> Source.Diagnostic.Note reason) reasons in
  let of_file () =
    file_error st module_.parsed ~notes
      "the C headers that this module uses conflict"
  in
  let origin
      ({ use = Value name | Type name; headers; _ } as entity :
        C_include.entity) =
    let headers = C_include.describe headers in
    match behind st ~lowered (structs_of_entity st core entity) with
    | Shown -> Format.asprintf "`%s` is from %s" name headers
    | Hidden_type symbol ->
        Format.asprintf "%s is behind the type `%s`, which `%s` hides" headers
          (Symbol.name symbol)
          (Module_id.name (Symbol.module_id symbol))
    | Hidden_somewhere ->
        Format.asprintf "%s is behind a type that another module hides" headers
  in
  match conflicting_entities st core.Core.headers with
  | None -> of_file ()
  | Some (earlier, later) -> (
      match (use_of_header st core earlier, use_of_header st core later) with
      | _, None -> of_file ()
      | use, Some (path, span) ->
          let label, related, not_shown =
            match (earlier.use, later.use, use) with
            | Value a, Value b, _ when String.equal a b ->
                (Format.asprintf "`%s` is in both" b, [], [])
            | _, _, Some (other, at) when Path.equal other path && at <> span ->
                (origin later, [ (at, origin earlier) ], [])
            | (Value _ | Type _), (Value _ | Type _), (Some _ | None) ->
                (origin later, [], [ Source.Diagnostic.Note (origin earlier) ])
          in
          add_diagnostics_at st path
            [
              Source.Diagnostic.error span ~label ~related
                ~notes:(not_shown @ notes)
                (Format.asprintf "the C headers %s and %s conflict"
                   (C_include.describe earlier.headers)
                   (C_include.describe later.headers));
            ];
          None)

(* A function of a header that is declared with `_Float32` can be called, but has no
   type for a pointer to it that is right for every C compiler:

     Parser parse = stdlib::strtof32;   // error
     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^  *)
let extended_float_as_pointer name float span =
  Source.Diagnostic.error span
    ~label:(Format.asprintf "`%s` is declared with the C type `%s`" name float)
    ~notes:
      [
        Note
          (Format.asprintf
             "`%s` is a type of its own in GCC, and a name for another one in \
              clang"
             float);
        Help
          (Format.asprintf
             "call `%s` in a function of your own, and use that one" name);
      ]
    (Format.asprintf "cannot use `%s` as a function pointer" name)

(* Only one is reported, as finding the place goes through all of [core]. *)
let check_extended_floats st (core : Core.t) =
  let floats =
    List.filter_map
      (fun ({ use; extended_float; _ } : C_include.entity) ->
        match (use, extended_float) with
        | Value name, Some { name = float; _ } -> Some (name, float)
        | Value _, None | Type _, _ -> None)
      core.headers
    |> String.Map.of_list
  in
  let as_pointer import =
    match Core_type.imported import with
    | Header_function name as global ->
        String.Map.find_opt name floats
        |> Option.map (fun float -> (global, name, float))
    | Native _ | C_symbol _ | Header_variable _ | Header_macro _ -> None
  in
  let report (global, name, float) =
    let is_the_use : Aggregates.used -> bool = function
      | Global used -> Core_type.equal_globals used global
      | Called _ | Type _ -> false
    in
    Aggregates.first_use is_the_use core
    |> Option.iter (fun (path, span) ->
        add_diagnostics_at st path [ extended_float_as_pointer name float span ])
  in
  if not (String.Map.is_empty floats) then
    Aggregates.used_of_headers core
    |> List.find_map as_pointer |> Option.iter report

(* A module becomes one C file, which includes all the headers that it uses. *)
let checked_headers st checked ~lowered (core : Core.t) =
  match core.headers with
  | [] -> Some core
  | headers -> (
      match headers_are_compatible st headers with
      | Ok () -> Some core
      | Error reasons -> headers_conflict st checked ~lowered core reasons)

(* What clang needs to read C that includes the headers of [entities]. Asking the
   C compiler for its directories takes longer than the rest, so it is not done
   if there are none. *)
let configuration_for st : C_include.entity list -> C_headers.configuration =
  function
  | [] -> { include_paths = []; system_paths = []; defines = [] }
  | _ :: _ -> header_configuration st

(* All that the applications of a module use of C is included in one C file too.
   If that cannot be, there is a first application that does not go with those
   before it. Most often it is one of those that it does not go with. *)
let check_headers_of_instances st parsed instances =
  let compatible headers =
    let headers =
      List.concat headers |> C_headers.in_order_of_imports st.headers
    in
    C_headers.check_compatible
      (configuration_for st headers)
      ~root:(Fs.working_directory ()) headers
  in
  let report reasons (at : Interface.application) ~conflicting =
    let related ({ at; _ } : Interface.application) =
      (at, "used by this one")
    in
    let notes =
      List.map (fun reason -> Source.Diagnostic.Note reason) reasons
    in
    add_diagnostics st parsed
      [
        Source.Diagnostic.error at.at ~notes
          ~label:"uses a header that conflicts"
          ~related:(List.map related conflicting)
          "the C headers that functor applications use conflict";
      ]
  in
  let rec find_conflict before = function
    | [] -> failwith "headers that conflict only together"
    | ((application, headers) as instance) :: rest -> (
        let upto = List.rev (instance :: before) in
        match compatible (List.map (fun (_, headers) -> headers) upto) with
        | Ok () -> find_conflict (instance :: before) rest
        | Error reasons ->
            let conflicts (_, other) =
              Result.is_error (compatible [ other; headers ])
            in
            let conflicting =
              match List.find_opt conflicts before with
              | Some instance -> [ instance ]
              | None when Result.is_error (compatible [ headers ]) -> []
              | None -> before
            in
            report reasons application
              ~conflicting:
                (List.map (fun (application, _) -> application) conflicting))
  in
  match compatible (List.map (fun (_, headers) -> headers) instances) with
  | Ok () -> ()
  | Error _ -> find_conflict [] instances

type placed = {
  path : Path.t;
  at : Source.Span.t;  (** of the application in that file that led to it *)
  made : Mono.made;
}

(* What each application in the file uses of C, also in the bodies of the functors
   that it leads to. *)
let headers_by_application applications made =
  let add headers { made = { written; instance; _ }; _ } =
    Symbol.Instance_id.Map.update written
      (fun before ->
        Some (instance.code.headers @ Option.value before ~default:[]))
      headers
  in
  let headers = List.fold ~init:Symbol.Instance_id.Map.empty add made in
  List.map
    (fun ({ instance_id; _ } as application : Interface.application) ->
      (application, Symbol.Instance_id.Map.find instance_id headers))
    applications

(* An error about the code of a functor is at the application in the file. If the
   body of another functor applies this one, the reader has to know of that. *)
let with_functors_between ({ application_id; applied_by; _ } : Mono.made)
    (diagnostic : Source.Diagnostic.t) =
  let steps =
    Modules.Functor_steps.to_functor application_id.functor_ applied_by
    |> Modules.Functor_steps.notes
  in
  { diagnostic with notes = diagnostic.notes @ steps }

let check_core subject core =
  match Core_check.run subject core with
  | Ok () -> ()
  | Error reason -> failwith (Format.asprintf "ill-typed Core: %s" reason)

(* The [.clm] of a module whose [.clmi] has been read. A module with no [.clmi]
   has been read in full, so nothing is left to ask of it. *)
let implementation_path st id =
  Ids.find_opt id st.interfaces
  |> Option.map (fun ({ file = { path; origin; _ }; _ } : interface) ->
      match origin with
      | Interface -> Path.with_extension "clm" path
      | Implementation -> failwith "a module that has been read in full")

(* For [Mono] and the bodies of functors only: no other phase sees the
   implementation of another module. The bodies of its functions are not read. *)
let implementation_behind st id =
  match (Ids.find_opt id st.implementations, implementation_path st id) with
  | (Some _ as implementation), _ -> implementation
  | None, Some path when exists st path ->
      let interface = Ids.find_opt id st.interfaces in
      let ({ parsed; diagnostics; _ } as implementation : declared) =
        read_implementation st id path ~interface
          ~resolve:(fun ~loaded names file ->
            Resolve.constexpr_functions ~loaded names Implementation file)
      in
      record_diagnostics st parsed diagnostics;
      st.implementations <- Ids.add id implementation st.implementations;
      Some implementation
  | None, (Some _ | None) -> None

(* What is made of a module: a file of C, for which each type and function has to
   be known, or only the list of its errors. *)
type goal = Code | Errors

let realized_by_implementation st id =
  implementation_behind st id
  |> Option.and_then (fun ({ types; _ } : declared) ->
      if has_errors st then None else Some (Lower.realized types))

(* A module is right or wrong by the interfaces alone, so with [Errors] a `.clm`
   that is missing or has errors itself is no error here. If it is there, it can
   show that two hidden types are defined as each other. *)
let hidden_types st : goal -> Mono.hidden_types = function
  | Code -> Needed
  | Errors ->
      let unavailable = ref Ids.empty in
      let without_new_errors id =
        let { read; implementations; _ } = st in
        let found = realized_by_implementation st id in
        if Option.is_none found then begin
          st.read <- read;
          st.implementations <- implementations;
          unavailable := Ids.add id () !unavailable
        end;
        found
      in
      Known_if
        (fun id ->
          if Ids.mem id !unavailable || has_errors st then None
          else without_new_errors id)

(* The place of the type [symbol] among [places], those of a file. One that a
   functor made is looked for in the body of the functor. *)
let find_type_place symbol places =
  let written =
    match Symbol.unapply symbol with
    | Some (_, written) -> written
    | None -> symbol
  in
  Symbol.Map.find_opt written places
  |> Option.map (fun (place : Type_places.t) -> (written, place))

(* The error for a [circle] of types that are each defined as the next one, at the
   first of them that one file defines, or [None] if it defines none. Say the
   file has

     type Two = same::Cell;     where the `Cell` of `same` is `two::Two` *)
let circle_of_types_in_file st ({ file; _ } as parsed) names circle =
  let places =
    Type_places.in_file ~loaded:st.loaded (Ast.File.decls file) names
  in
  circle
  |> List.find_map (fun symbol ->
      find_type_place symbol places
      |> Option.map (fun (written, (place : Type_places.t)) ->
          match place with
          | Written at -> Interface.defined_as_itself at
          | By_module at -> Interface.leads_back_to_itself written at))
  |> Option.map (fun error -> (parsed, error))

(* What the file says about the types of the [circle] that it defines itself:

     `b.clm` defines `B` as `a::A*?` *)
let types_of_circle_in_file st ({ file; text; _ } : parsed) names circle =
  let places =
    Type_places.in_file ~loaded:st.loaded (Ast.File.decls file) names
  in
  List.filter_map
    (fun symbol ->
      match find_type_place symbol places with
      | Some (written, Written at) ->
          Some
            (Source.Diagnostic.Note
               (Format.asprintf "`%s.clm` defines `%s` as `%s`"
                  (Module_id.name (Symbol.module_id written))
                  (Symbol.name written) (Source.Span.text text at)))
      | Some (_, By_module _) | None -> None)
    circle

(* The same for a [circle] of modules, as with

     module s = b::t;           where `b.clm` has `module t = a::s;` *)
let circle_of_modules_in_file st ({ file; _ } as parsed) names circle =
  circle
  |> List.find_map (fun ({ module_id; path } : Mono.named_module) ->
      if Module_id.equal module_id (Modules.id names) then
        Type_places.of_module_in_file ~loaded:st.loaded (Ast.File.decls file)
          names ~path
        |> Option.map (Modules.defined_as_itself (String.concat "::" path))
      else None)
  |> Option.map (fun error -> (parsed, error))

(* The error for a circle at a definition in it, which [find] looks for: in this
   file if it is there, and otherwise in one of the files of [module_ids], whose
   `.clm` was read to find the circle. *)
let at_definition st ({ parsed; names; _ } : resolved) module_ids find =
  let in_other id =
    Ids.find_opt id st.implementations
    |> Option.and_then (fun ({ parsed; names; _ } : declared) ->
        find parsed names)
  in
  match find parsed names with
  | Some _ as here -> here
  | None ->
      Module_id.Set.of_list module_ids
      |> Module_id.Set.to_list |> List.find_map in_other

(* [error], which is in [file], with what the other files of the circle say. *)
let with_types_of_circle st (resolved : resolved) circle (file : parsed)
    (error : Source.Diagnostic.t) =
  let modules = List.map Symbol.module_id circle |> Module_id.Set.of_list in
  let files =
    (resolved.parsed, resolved.names)
    :: (Module_id.Set.to_list modules
       |> List.filter_map (fun id ->
           Ids.find_opt id st.implementations
           |> Option.map (fun ({ parsed; names; _ } : declared) ->
               (parsed, names))))
  in
  let notes =
    List.concat_map
      (fun ((({ path; _ } : parsed) as parsed), names) ->
        if Path.equal path file.path then []
        else types_of_circle_in_file st parsed names circle)
      files
  in
  { error with notes = error.notes @ notes }

let not_monomorphised st ({ parsed; types; _ } as resolved : resolved) :
    Mono.error -> unit =
  let { applications; _ } : Interface.realized = types.realized in
  let defined_as_itself ?(explain = fun _ error -> error) what name circle find
      =
    match at_definition st resolved circle find with
    | Some (file, error) -> add_diagnostics st file [ explain file error ]
    | None ->
        add_diagnostics st parsed
          [
            Source.Diagnostic.file_error
              (Format.asprintf "%s `%s` is defined as itself" what name);
          ]
  in
  let inside id path = String.concat "::" (Module_id.name id :: path) in
  let cannot_find_implementation id ~declares =
    let name = Module_id.name id in
    add_diagnostics st parsed
      [
        Source.Diagnostic.file_error
          ~notes:
            [
              Note
                (Format.asprintf
                   "`%s.clmi` declares %s, and only `%s.clm` says what it is"
                   name declares name);
            ]
          (Format.asprintf "cannot find `%s.clm`" name);
      ]
  in
  function
  | Defined_as_itself { module_ = { module_id; path } as module_; through } ->
      let circle = module_ :: through in
      defined_as_itself "module" (inside module_id path)
        (List.map
           (fun ({ module_id; path = _ } : Mono.named_module) -> module_id)
           circle)
        (fun parsed names -> circle_of_modules_in_file st parsed names circle)
  | Type_defined_as_itself { symbol; through } ->
      let circle = symbol :: through in
      let name =
        Symbol.Owner.path (Symbol.owner symbol) @ [ Symbol.name symbol ]
        |> inside (Symbol.module_id symbol)
      in
      defined_as_itself "type" name
        ~explain:(with_types_of_circle st resolved circle)
        (List.map Symbol.module_id circle) (fun parsed names ->
          circle_of_types_in_file st parsed names circle)
  | Applied_in_own_body { at; circle } ->
      add_diagnostics st parsed
        [
          (let { at; applied_by; _ } : Interface.application =
             Symbol.Instance_id.Map.find at applications
           in
           Modules.Applied_in_own_body.through_others circle ~applied_by at);
        ]
  | (Not_available _ | Type_not_available _) when has_errors st -> ()
  | Not_available id ->
      cannot_find_implementation id
        ~declares:"a module or a functor by its module type"
  | Type_not_available symbol ->
      cannot_find_implementation (Symbol.module_id symbol)
        ~declares:(Format.asprintf "the type `%s`" (Symbol.name symbol))

(* A module with functors that are applied, checked as far as they need it. *)
type with_functors = {
  file : Path.t;
  text : string;
  types : Interface.t;
  typed : Typed.t;
}

(* The `.clm` of a module that has been read, by itself or behind its `.clmi`. *)
let implementation_with_functors st id =
  match Ids.find_opt id st.interfaces with
  | Some { file = { origin = Implementation; _ } as file; constexpr; _ } ->
      Some (file, Known_types.reached_by_module st.known id, None, constexpr)
  | Some { file = { origin = Interface; _ }; _ } ->
      implementation_behind st id
      |> Option.map
           (fun
             ({ parsed; names; noted_names; noted; types; real; constexpr; _ } :
               declared)
           -> (file_of parsed names ~noted_names noted, types, real, constexpr))
  | None -> failwith "a functor of a module that was not read"

(* The bodies of the functors in another module. An error in one is found again
   when that module is compiled, and so is a warning, which is left to that. *)
let check_functors_of st id =
  implementation_with_functors st id
  |> Option.map
       (fun
         ( ({ path; text; tree; names; _ } : file),
           types,
           real,
           { Artifact.uses; checked } )
       ->
         let resolved, name_diagnostics =
           Resolve.functors ~loaded:st.loaded names tree ~after:uses
         in
         let { Check.typed; diagnostics; constants = _ } =
           Check.functors_of target ~loaded:st.loaded names ~resolved
             ~interface:types ~real ~constexpr:checked
             ~of_modules:(of_modules st) { path; text } tree
         in
         name_diagnostics @ diagnostics
         |> List.filter Source.Diagnostic.is_error
         |> add_diagnostics_at st path;
         { file = path; text; types; typed })

module Functors = Symbol.Application.Functor_map

(* Core is checked after each phase that makes it, so that a mistake is found in
   the one that made it. *)
let checked_core st subject core =
  if st.options.verify then check_core subject core;
  core

(* The name of the functor that makes [made], with the modules it is in. *)
let path_of_functor ({ application_id; _ } : Mono.made) =
  Symbol.Application.path application_id.functor_ |> String.concat "::"

(* Gives the Core of the bodies of the functors in any module, or [None] if it has
   errors. Another module is only checked once it is asked for. *)
let bodies_of_functors st { module_; checked = { typed; _ } } =
  let own = Modules.id module_.names in
  let checked module_id =
    if Module_id.equal module_id own then
      let { path; text; _ } = module_.parsed in
      Some { file = path; text; types = module_.types; typed }
    else check_functors_of st module_id
  in
  let lowered { file; text; types; typed } =
    let symbols =
      Symbol.Supply.create typed.module_id ~next_index:typed.next_index
    in
    Lower.functors ~symbols ~interface:types ~file ~text typed
    |> List.map (fun (functor_id, body) ->
        (functor_id, Lazy.map (checked_core st Core_check.Functor_body) body))
    |> List.to_seq |> Functors.of_seq
  in
  let bodies = ref Ids.empty in
  let bodies_in module_id =
    match Ids.find_opt module_id !bodies with
    | Some known -> known
    | None ->
        let checked = checked module_id in
        let found =
          if has_errors st then None else Option.map lowered checked
        in
        bodies := Ids.add module_id found !bodies;
        found
  in
  bodies_in

(* Two applications of a functor to the same arguments have the same types and
   the same code, so what is wrong with them is reported at the first. Each one
   is with the file that it is in and with what it makes. *)
let first_of_each_application made =
  let add (seen, first) ({ made = { application_id; _ }; _ } as one) =
    if Symbol.Application.Set.mem application_id seen then (seen, first)
    else (Symbol.Application.Set.add application_id seen, one :: first)
  in
  let _, first = List.fold ~init:(Symbol.Application.Set.empty, []) add made in
  List.rev first

type too_large_at = { path : Path.t; at : Source.Span.t; ty : Core.ty }

module Too_large_at = Set.Make (struct
  type t = too_large_at

  let compare { path; at; ty } other =
    match Stdlib.compare (path, at) (other.path, other.at) with
    | 0 -> Core_type.compare ty other.ty
    | order -> order
end)

(* The types that are too large in the code of an application, or that an abstract
   type of it is. *)
let too_large_in ({ instance = { code; abstract_types }; _ } : Mono.made) =
  let types =
    List.map
      (fun ({ ty; _ } : Mono.Instance.abstract_type) -> ty)
      abstract_types
  in
  let adts =
    List.fold ~init:code.adts
      (fun all ({ adts; _ } : Mono.Instance.abstract_type) ->
        Symbol.Body_id.Map.union (fun _ adt _ -> Some adt) all adts)
      abstract_types
  in
  Core_layout.too_large ~also:types { code with adts }

(* What only the code of an application has can be too large too, and so can what
   an abstract type of it is. Both are there once `Mono` has put the arguments
   in the body of the functor, and no phase before it may look at the body.

   A functor can also show what one that it applies makes. In

     module g(x : Any) { module q = sorted(x); type T = q::Set; }
     module a = g(big);

   `a::T` is too large in `g(big)` as in the `sorted(big)` that it makes. That is
   one type at one place, and is reported once, for `sorted`. In [made] that comes
   after `g(big)`, so the last one is looked at first. *)
let check_sizes_of_made st made =
  let report reported { path; at; made } =
    let found =
      too_large_in made
      |> List.filter (fun ({ ty; _ } : Core_layout.too_large) ->
          not (Too_large_at.mem { path; at; ty } reported))
    in
    found
    |> List.map (fun ({ ty; reason } : Core_layout.too_large) ->
        Size_errors.made_by_application ~only_in_code_of:(path_of_functor made)
          Core_text.pp_qualified_ty ty reason at
        |> with_functors_between made)
    |> add_diagnostics_at st path;
    List.fold ~init:reported
      (fun reported ({ ty; _ } : Core_layout.too_large) ->
        Too_large_at.add { path; at; ty } reported)
      found
  in
  List.fold ~init:Too_large_at.empty report
    (List.rev (first_of_each_application made))
  |> ignore

(* A struct in the body of a functor has size 0 for some arguments only, and the
   body can pass it to a `printf`. *)
let check_variadic_arguments_of_made st made =
  let check { path; at; made } =
    let { instance = { code; _ }; _ } : Mono.made = made in
    Core_layout.zero_for_dots code
    |> List.map (fun ty ->
        Size_errors.zero_for_dots_in_code_of (path_of_functor made)
          Core_text.pp_qualified_ty ty at
        |> with_functors_between made)
    |> add_diagnostics_at st path
  in
  first_of_each_application made |> List.iter check

let header_struct_with_member st ty program : Size_errors.header_struct option =
  Aggregates.having_member ty program
  |> List.find_map (fun id ->
      C_headers.header_of_struct st.headers id
      |> Option.map (fun header : Size_errors.header_struct ->
          {
            name = Symbol.Body_id.name id;
            header = Symbol.Named_file.name (Header header);
          }))

(* An application in another file can make a type that is too large, and only
   this module uses it:

     user.clm     module a = many(bytes);
     main.clm     module user = #include "user";
                  user::a::Cell*? none = nullptr;

   The error is that of `user.clm`, at its application. That file is not
   compiled here, and what else is wrong with it is not looked for.

   One that no application makes is from a C header. A type that is written in
   a file of Clam was checked when the file was read. *)
let check_sizes_of_program st parsed ~known_abstract_types program =
  match Core_layout.too_large program with
  | [] -> ()
  | _ :: _ as types ->
      List.rev st.applications_read
      |> List.map
           (fun
             ( path,
               ({ instance_id; application_id; at; _ } : Interface.application)
             )
           ->
             let instance : Mono.Instance.t =
               {
                 code = Mono.together path [];
                 abstract_types = known_abstract_types instance_id;
               }
             in
             let made : Mono.made =
               {
                 written = instance_id;
                 application_id;
                 applied_by = [];
                 instance;
               }
             in
             { path; at; made })
      |> check_sizes_of_made st;
      if not (has_errors st) then
        types
        |> List.map (fun ({ ty; reason = _ } : Core_layout.too_large) ->
            let in_struct = header_struct_with_member st ty program in
            Size_errors.used_by_file ?in_struct Core_text.pp_qualified_ty ty)
        |> add_diagnostics st parsed

(* The names of the C symbols in [imports] that have more than one type there. *)
let with_two_types imports =
  let add found import =
    match Core_type.imported import with
    | C_symbol name ->
        String.Map.update name
          (fun others -> Some (import :: Option.value others ~default:[]))
          found
    | Native _ | Header_function _ | Header_variable _ | Header_macro _ -> found
  in
  List.fold ~init:String.Map.empty add imports
  |> String.Map.filter (fun _ imports ->
      match List.sort_uniq Core_type.compare_imports imports with
      | [] | [ _ ] -> false
      | _ :: _ :: _ -> true)
  |> String.Map.bindings
  |> List.map (fun (name, _) -> name)

(* `Externs.check` lets two declarations differ in an abstract type. What that is
   is known now. *)
let check_externs st ({ parsed; types; externs; _ } : resolved)
    ({ program; made; real_import; _ } : Mono.monomorphised) =
  let real symbol =
    Symbol.Map.find symbol types.values
    |> Lower.declaration symbol |> real_import
  in
  program.imports
  @ List.concat_map
      (fun ({ instance = { code; _ }; _ } : Mono.made) -> code.imports)
      made
  |> with_two_types
  |> Externs.check_used ~known:types externs ~differ:(fun a b ->
      not (Core_type.equal_imports (real a) (real b)))
  |> add_diagnostics st parsed

type generated = {
  checked : checked;
  program : Core.t;
  instances : Core.t option;
      (** the code of all applications in the module, if it has any *)
}

(* The `constexpr` functions that the `.clmi` of the module [id] defines, for the
   C of its `.clm`, which puts the types of [real] in them. *)
let inherited_functions st ~symbols ~real id =
  match (real, Ids.find_opt id st.interfaces) with
  | Some real, Some { file = { path; text; _ }; constexpr; _ } ->
      Check.functions_without_errors constexpr.checked
      |> Lower.inherited ~symbols
           ~interface:(Known_types.of_module st.known id)
           ~real ~file:path ~text
  | None, _ -> Lower.nothing_inherited
  | Some _, None -> failwith "a `.clmi` that was not read"

(* From a file to the Core that the C is made of, or [None] if there is an
   error. *)
let generate st goal path =
  let checked = check_module st path in
  let ({ parsed; names; types; applications; _ } : resolved) =
    checked.module_
  in
  if has_errors st then None
  else
    let ({ checked = { typed; _ }; _ } : checked) = checked in
    let symbols =
      Symbol.Supply.create typed.module_id ~next_index:typed.next_index
    in
    let { path; text; _ } = parsed in
    let inherited =
      inherited_functions st ~symbols ~real:checked.module_.real
        (Modules.id names)
    in
    let core =
      Lower.run ~symbols ~interface:types ~file:path ~text ~inherited typed
      |> checked_core st Module
    in
    let instance_ids =
      List.map
        (fun ({ instance_id; _ } : Interface.application) -> instance_id)
        applications
    in
    let bodies_in = bodies_of_functors st checked in
    let body_of (functor_ : Symbol.Application.functor_) =
      bodies_in functor_.module_id
      |> Option.map (fun bodies -> Lazy.force (Functors.find functor_ bodies))
    in
    (* `Mono` stops at the first body with a mistake, so this asks for those of
       other files as well. *)
    List.iter
      (fun ({ application_id; _ } : Interface.application) ->
        ignore (bodies_in application_id.functor_.module_id))
      applications;
    match
      Mono.run (Lower.realized types) ~hidden_types:(hidden_types st goal)
        ~implementation:(realized_by_implementation st)
        ~own:(Modules.id names) ~body_of ~applications:instance_ids core
    with
    | Error error ->
        not_monomorphised st checked.module_ error;
        None
    | Ok ({ program; made; known_abstract_types; _ } as monomorphised) ->
        check_externs st checked.module_ monomorphised;
        let checked_as_written core =
          checked_core st Module core
          |> with_headers_for_c st |> with_headers_of_structs st
        in
        let program = checked_as_written program in
        let codes =
          List.map
            (fun ({ instance = { code; _ }; _ } : Mono.made) ->
              checked_as_written code)
            made
        in
        let places =
          applications
          |> List.map (fun ({ instance_id; at; _ } : Interface.application) ->
              (instance_id, at))
          |> Symbol.Instance_id.Map.of_list
        in
        let made =
          List.map
            (fun ({ written; _ } as made : Mono.made) ->
              { path; at = Symbol.Instance_id.Map.find written places; made })
            made
        in
        headers_by_application applications made
        |> check_headers_of_instances st parsed;
        List.iter (check_extended_floats st) (program :: codes);
        check_sizes_of_made st made;
        check_variadic_arguments_of_made st made;
        if not (has_errors st) then
          check_sizes_of_program st parsed ~known_abstract_types program;
        checked_headers st checked ~lowered:core program
        |> Option.and_then (fun program ->
            if has_errors st then None
            else
              let instances =
                match codes with
                | [] -> None
                | _ :: _ -> Some (together st path codes)
              in
              Some { checked; program; instances })

let check options path =
  start options ~compiled:path @@ fun st ->
  generate st Errors path |> Option.map ignore

(* What a `main` with these parameters takes: nothing, for `int main()`, or the
   command line, for `int main(char*[] args)`. [None] for any other. *)
let main_parameters : Ty.t list -> C_backend.parameters option = function
  | [] -> Some No_parameters
  | [
      Slice
        {
          element =
            Pointer
              {
                pointee = Integer (Plain_char _);
                access = to_char;
                alignment = Own;
                aliasing = May_alias;
              };
          access = to_pointer;
          alignment = Own;
        };
    ]
    when to_char = Ty.full_access && to_pointer = Ty.full_access ->
      Some Arguments
  | _ -> None

(* The program's `main`, or [None] with an error if it is missing or has the
   wrong type. *)
let entry_point st { module_ = { names; types; parsed; _ }; _ } :
    C_backend.entry_point option =
  match Modules.find "main" names with
  | Some (Known { symbol; _ }) -> (
      let parameters =
        match Symbol.Map.find_opt symbol types.values with
        | Some
            {
              kind =
                Function { signature = { params; result = Integer ty; _ }; _ };
              linkage = Native;
            }
          when Integer.equal ty Integer.int ->
            main_parameters (Iarray.to_list params)
        | _ -> None
      in
      match parameters with
      | Some parameters -> Some { main = symbol; parameters }
      | None ->
          file_error st parsed
            ~notes:[ Note "expected `int()` or `int(char*[] args)`" ]
            "`main` function has the wrong type")
  | Some (Unknown | Unusable _) | None ->
      file_error st parsed "`main` function not found"

(* One module compiled *)

type role = Module | Root
type lowered = { core : Core.t; functors : Core.t option; files : Path.t list }

type compiled = {
  c : string;
  functors : string option;
  warnings_in_functors : source list;
  files : Path.t list;
}

(* The file that is compiled comes first, and then the others in the order in which
   they were read. *)
let files_read st =
  let compiled, others =
    Sources.in_order st.read
    |> List.map (fun (s : source) -> s.path)
    |> List.partition (Path.equal st.compiled)
  in
  compiled @ others @ C_headers.files st.headers

(* [None] if a module that must have a `main` has none. *)
let entry_point_of_role st checked = function
  | Module -> Some None
  | Root -> entry_point st checked |> Option.map Option.some

let lower options path =
  start options ~compiled:path @@ fun st ->
  generate st Code path
  |> Option.map (fun { program; instances; checked = _ } : lowered ->
      { core = program; functors = instances; files = files_read st })

(* Of every file that something in [core] is from. *)
let source_lines st (core : Core.t) =
  let files =
    List.map (fun (v : Core.variable) -> v.file) core.variables
    @ List.map (fun (f : Core.fn) -> f.file) core.functions
    |> Path.Set.of_list
  in
  Sources.in_order st.read
  |> List.filter (fun (s : source) -> Path.Set.mem s.path files)
  |> List.map (fun (s : source) -> (s.path, Source.Lines.of_text s.text))
  |> Path.Map.of_list

type emitted = {
  c : string;
  warnings : Source.Diagnostic.t list Path.Map.t;  (** by the file *)
}

let header_names { headers; _ } : C_backend.header_names =
  {
    struct_of_header = C_headers.struct_in_c headers;
    macros = C_headers.macros headers;
  }

(* The C is made here, so what clang finds in it is about the program. *)
let emit ?entry_point st core =
  let root = Fs.working_directory () in
  let source_lines =
    if st.options.line_directives then Some (source_lines st core) else None
  in
  let { C_backend.text; source_map } =
    C_backend.emit ?source_lines ?entry_point ~root
      ~header_names:(header_names st) core
  in
  let warnings =
    C_warnings.diagnostics
      (configuration_for st core.headers)
      ~root ~header:C_backend.header
      ~without_text:(if st.options.verify then Raises else Is_shown)
      source_map ~core text
  in
  { c = text; warnings }

(* A warning about the C of a functor's body is found where it is applied, also
   if the functor is in another file. The compilation of that file has no C to
   find it in. An error there is one of this module, so that nothing is made. *)
let warnings_in_functors st ({ path = own; _ } : parsed) { warnings; _ } =
  let of_this_module, elsewhere =
    Path.Map.partition
      (fun path diagnostics ->
        Path.equal path own
        || List.exists Source.Diagnostic.is_error diagnostics)
      warnings
  in
  Path.Map.iter (add_diagnostics_at st) of_this_module;
  Sources.in_order st.read
  |> List.filter_map (fun (s : source) ->
      Path.Map.find_opt s.path elsewhere
      |> Option.map (fun diagnostics -> { s with diagnostics }))

let compile options role path =
  start options ~compiled:path @@ fun st ->
  generate st Code path
  |> Option.and_then (fun { checked; program; instances } ->
      entry_point_of_role st checked role
      |> Option.map (fun entry_point ->
          let { module_ = { parsed; _ }; _ } = checked in
          let { c; warnings } = emit st program ?entry_point in
          Path.Map.iter (add_diagnostics_at st) warnings;
          let functors = Option.map (emit st) instances in
          {
            c;
            functors = Option.map (fun ({ c; _ } : emitted) -> c) functors;
            warnings_in_functors =
              Option.fold ~none:[]
                ~some:(warnings_in_functors st parsed)
                functors;
            files = files_read st;
          }))

let runtime = C_backend.runtime target
let header = C_backend.header

(* The modules of a program *)

type scanned = {
  implementation : Path.t;
  interfaces : Path.t list;
  applies_functors : bool;
}

(* A module is known here by the path of its [.clm], which may not be there. *)

let declarations st path = Ast.File.decls (parse_file st path).file

let included_by st path decls =
  decls
  |> List.concat_map Modules.included_modules
  |> List.filter_map (fun ({ name; _ } : Modules.included_module) ->
      included_module st ~from:path name)

let require_code implementation =
  let interface = interface_of implementation in
  if Fs.exists interface && not (Fs.exists implementation) then
    raise
      (Failed
         (Format.asprintf "cannot find `%a` to compile for `%a`" Path.pp
            implementation Path.pp interface))

(* A module, and the `.clm` of each one that it includes. One that is not there
   is left out: it is an error for the compiler to report. *)
let scan_module st implementation =
  let own_interface = List.filter Fs.exists [ interface_of implementation ] in
  let decls = declarations st implementation in
  let included =
    List.concat_map
      (fun path -> included_by st path (declarations st path))
      own_interface
    @ included_by st implementation decls
  in
  let interfaces =
    own_interface @ List.filter_map (interface_file st) included
    |> List.sort_uniq Path.compare
  in
  let applies_functors = List.exists Modules.applies_functor decls in
  ({ implementation; interfaces; applies_functors }, included)

let modules_of_program ~include_paths path =
  with_state
    {
      include_paths;
      defines = [];
      verify = false;
      constexpr_steps = Core_eval.default_steps;
      constexpr_depth = Core_eval.default_depth;
      line_directives = false;
      project_root = Path.here;
    }
    ~open_files:Path.Map.empty ~compiled:path
  @@ fun st ->
  require_implementation path;
  let rec visit (seen, modules) implementation =
    require_code implementation;
    let id = id_of st implementation in
    if Ids.mem id seen then (seen, modules)
    else
      let module_, included = scan_module st implementation in
      List.fold ~init:(Ids.add id () seen, module_ :: modules) visit included
  in
  let _, modules = visit (Ids.empty, []) path in
  List.rev modules
