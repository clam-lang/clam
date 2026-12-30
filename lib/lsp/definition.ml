module Types = Linol.Lsp.Types

type goal = Declaration | Definition
type target = { path : Path.t; text : string; span : Source.Span.t }

let in_source ({ path; text; _ } : Driver.file) span = { path; text; span }

(* A place in a C header. It is the start of the name only, as a macro can
   declare a name that is not written there. [None] if the header has gone since
   it was read. *)
let in_header ({ file; offset } : C_include.place) =
  match Fs.read file with
  | text -> Some { path = file; text; span = Source.Span.make offset offset }
  | exception Sys_error _ -> None

(* A name that is declared in a function: a variable or a parameter. *)
let in_function (analysis : Driver.analysis) symbol =
  Resolve.definition_start symbol analysis.uses
  |> Option.and_then (fun start ->
      Cst.Node.token_at_offset start (Ast.syntax analysis.root.tree))
  |> Option.map (fun (at : Cst.Node.token) ->
      in_source analysis.root at.token.span)

let first = function [] -> None | found :: _ -> Some found
let last found = first (List.rev found)

let symbol_in symbol file =
  Declarations.in_file file
  |> List.filter_map (fun (declared, (token : Token.t)) ->
      if Symbol.equal declared symbol then Some (in_source file token.span)
      else None)

let module_in module_ (file : Driver.file) =
  if Symbol.Module_id.equal (Modules.id file.names) (Modules.id module_) then
    [ in_source file (Source.Span.make 0 0) ]
  else []

(* The functions below look for a symbol or a module through several files.
   [find] gives the places of it in one file, in order. *)

let split files =
  List.partition
    (fun (file : Driver.file) -> file.origin = Symbol.Body_id.Interface)
    files

(* The first place, with the interfaces before the code. *)
let declaration files find =
  let interfaces, implementations = split files in
  List.find_map (fun file -> first (find file)) (interfaces @ implementations)

(* Where something is defined, by the first of these that has it:

   - a `.clm` that was read, as the root is
   - the `.clm` beside a `.clmi` that declares it, which is read now
   - that `.clmi`, as for a type that only the interface has

   In a file it is the last place, as a function that is also declared has its
   body there. *)
let definition doc files find =
  let interfaces, implementations = split files in
  let from_interface interface =
    last (find interface)
    |> Option.map (fun declared ->
        Document.implementation doc interface
        |> Option.and_then (fun file -> last (find file))
        |> Option.value ~default:declared)
  in
  match List.find_map (fun file -> last (find file)) implementations with
  | Some target -> Some target
  | None -> List.find_map from_interface interfaces

let in_files goal doc (analysis : Driver.analysis) find =
  match goal with
  | Declaration -> declaration analysis.files find
  | Definition -> definition doc analysis.files find

let header_place goal ({ declared; defined } : C_headers.places) =
  match goal with
  | Declaration -> declared
  | Definition -> Option.value ~default:declared defined

let of_symbol goal doc (analysis : Driver.analysis) symbol =
  match in_function analysis symbol with
  | Some target -> Some target
  | None -> (
      match Symbol.Map.find_opt symbol analysis.header_places with
      | Some places -> in_header (header_place goal places)
      | None ->
          let declared =
            Instances.declared_as (Instances.in_files analysis.files) symbol
          in
          in_files goal doc analysis (symbol_in declared))

(* A module that is given a module type, or that a functor makes, is declared
   where its name is, and so is the parameter of a functor. *)
let of_instance (analysis : Driver.analysis) module_ =
  Instances.place_of (Instances.in_files analysis.files) module_
  |> Option.map (fun (file, (name : Token.t)) -> in_source file name.span)

let of_functor goal doc (analysis : Driver.analysis) functor_ =
  let functor_ =
    Instances.functor_declared_as (Instances.in_files analysis.files) functor_
  in
  in_files goal doc analysis (fun file ->
      Functors.in_file functor_ file
      |> List.map (fun ({ file; name; _ } : Functors.t) ->
          in_source file name.span))

let of_module_type (analysis : Driver.analysis) ~name declares =
  Module_types.written_as analysis.files
    (Instances.in_files analysis.files)
    ~name declares
  |> Option.map (fun ({ file; name; _ } : Module_types.t) ->
      in_source file name.span)

let of_module goal doc analysis module_ =
  match (Modules.header_files module_, of_instance analysis module_) with
  | [], Some target -> [ target ]
  | [], None -> in_files goal doc analysis (module_in module_) |> Option.to_list
  | files, _ ->
      List.filter_map
        (fun header ->
          in_header { file = Symbol.Header_id.file header; offset = 0 })
        files

let location (doc : Document.t) { path; text; span } =
  let positions = Text_pos.make (Text_pos.encoding doc.positions) text in
  Types.Location.create ~uri:(Document.uri_of doc path)
    ~range:(Text_pos.range positions span)

let at goal (doc : Document.t) position =
  Result.to_option doc.analysis
  |> Option.and_then (fun analysis ->
      Cursor.at analysis (Text_pos.offset doc.positions position)
      |> Option.map (fun ({ subject; _ } : Cursor.t) ->
          match subject with
          | Symbol symbol ->
              of_symbol goal doc analysis symbol |> Option.to_list
          | Module module_ -> of_module goal doc analysis module_
          | Module_type { name; declares } ->
              of_module_type analysis ~name declares |> Option.to_list
          | Functor functor_ ->
              of_functor goal doc analysis functor_ |> Option.to_list))
  |> Option.value ~default:[]
  |> List.map (location doc)
