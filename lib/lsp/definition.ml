module Types = Linol.Lsp.Types

type goal = Declaration | Definition
type written_in = Clam of Driver.file | C_header

type target = {
  path : Path.t;
  text : string;
  span : Source.Span.t;
  written_in : written_in;
}

let in_source ({ path; text; _ } as file : Driver.file) span =
  { path; text; span; written_in = Clam file }

(* A place in a C header. It is the start of the name only, as a macro can
   declare a name that is not written there. [None] if the header has gone since
   it was read. *)
let in_header ({ file; offset } : C_include.place) =
  match Fs.read file with
  | text ->
      Some
        {
          path = file;
          text;
          span = Source.Span.make offset offset;
          written_in = C_header;
        }
  | exception Sys_error _ -> None

(* Where something is written in the files of a check, in the order of the files.
   The places in one file come together. *)
type places = (Driver.file * target) list

(* What the files of one check declare, found once for all the searches of a
   request, so that each step of a search is a lookup. *)
type checked = {
  instances : Semantic.Instances.index Lazy.t;
  module_types : Semantic.Module_types.index Lazy.t;
  symbols : places Symbol.Map.t Lazy.t;
      (** where each symbol is declared outside of functions *)
  modules : Driver.file list Symbol.Module_id.Map.t Lazy.t;
      (** the files of each module: its [.clmi] and its [.clm] *)
  functors : places Symbol.Application.Functor_map.t Lazy.t;
  in_functions : Source.Offset.t Symbol.Map.t Lazy.t;
      (** where the root declares each name in a function *)
}

type context = {
  doc : Document.t;
  checked : (Path.t, checked) Hashtbl.t;  (** by the root of the check *)
  implementations :
    (Path.t, (Driver.analysis * Semantic.Instances.beside) option) Hashtbl.t;
      (** by the [.clmi] that each [.clm] is beside *)
  tokens : (Path.t, Cst.Node.token Source.Offset.Map.t) Hashtbl.t;
      (** of each file, by where they start *)
}

let context doc =
  {
    doc;
    checked = Hashtbl.create 4;
    implementations = Hashtbl.create 4;
    tokens = Hashtbl.create 4;
  }

let declared_symbols files =
  let add file index (symbol, (name : Token.t)) =
    Symbol.Map.update symbol
      (fun known ->
        Some ((file, in_source file name.span) :: Option.value ~default:[] known))
      index
  in
  List.fold_left
    (fun index file ->
      List.fold_left (add file) index (Semantic.Declarations.in_file file))
    Symbol.Map.empty files
  |> Symbol.Map.map List.rev

let files_of_modules files =
  List.fold_left
    (fun index (file : Driver.file) ->
      Symbol.Module_id.Map.update (Modules.id file.names)
        (fun known -> Some (file :: Option.value ~default:[] known))
        index)
    Symbol.Module_id.Map.empty files
  |> Symbol.Module_id.Map.map List.rev

let written_functors files =
  Semantic.Functors.in_files files
  |> Symbol.Application.Functor_map.map
       (List.map (fun ({ file; name; _ } : Semantic.Functors.t) ->
            (file, in_source file name.span)))

let tokens_by_start context (file : Driver.file) =
  Remembered.find_or_add context.tokens file.path (fun () ->
      Cst.Node.tokens (Ast.syntax file.tree)
      |> List.fold_left
           (fun index (at : Cst.Node.token) ->
             Source.Offset.Map.add at.token.span.start at index)
           Source.Offset.Map.empty)

let checked context (analysis : Driver.analysis) =
  Remembered.find_or_add context.checked analysis.root.path (fun () ->
      let instances = lazy (Semantic.Instances.in_files analysis.files) in
      {
        instances;
        module_types =
          lazy
            (Semantic.Module_types.index analysis.files (Lazy.force instances));
        symbols = lazy (declared_symbols analysis.files);
        modules = lazy (files_of_modules analysis.files);
        functors = lazy (written_functors analysis.files);
        in_functions = lazy (Resolve.definition_starts analysis.uses);
      })

let instances context analysis = Lazy.force (checked context analysis).instances

(* [implementation context interface] is the check of the [.clm] beside
   [interface], with what it defines the modules and the functors of [interface]
   as. It is read and checked once for a request. *)
let implementation context (interface : Driver.file) =
  Remembered.find_or_add context.implementations interface.path (fun () ->
      Document.implementation context.doc interface
      |> Option.map (fun (analysis : Driver.analysis) ->
          (analysis, Semantic.Instances.beside_interface analysis.root)))

(* A name that is declared in a function: a variable or a parameter. *)
let in_function context (analysis : Driver.analysis) symbol =
  let checked = checked context analysis in
  Symbol.Map.find_opt symbol (Lazy.force checked.in_functions)
  |> Option.and_then (fun start ->
      Source.Offset.Map.find_opt start (tokens_by_start context analysis.root))
  |> Option.map (fun (name : Cst.Node.token) ->
      in_source analysis.root name.token.span)

let first = function [] -> None | found :: _ -> Some found
let last found = first (List.rev found)

let symbol_in symbol checked =
  Symbol.Map.find_opt symbol (Lazy.force checked.symbols)
  |> Option.value ~default:[]

let module_in module_ checked =
  Symbol.Module_id.Map.find_opt (Modules.id module_)
    (Lazy.force checked.modules)
  |> Option.value ~default:[]
  |> List.map (fun file ->
      ( file,
        in_source file
          (Source.Span.make Source.Offset.start_of_file
             Source.Offset.start_of_file) ))

let is_interface ((file : Driver.file), _) =
  file.origin = Symbol.Body_id.Interface

(* The places in the first file that has any. *)
let in_first_file = function
  | [] -> []
  | ((first : Driver.file), _) :: _ as places ->
      List.filter (fun ((file : Driver.file), _) -> file == first) places

(* The first place, with the interfaces before the code. *)
let declaration places =
  let interfaces, implementations = List.partition is_interface places in
  first (interfaces @ implementations) |> Option.map snd

(* Where something is defined, by the first of these that has it:

   - a `.clm` that was read, as the root is
   - the `.clm` beside a `.clmi` that declares it, which is read now
   - that `.clmi`, as for a type that only the interface has

   In a file it is the last place, as a function that is also declared has its
   body there. [where] finds the places in the files of a check. *)
let definition context places where =
  let interfaces, implementations = List.partition is_interface places in
  let from_interface (interface, declared) =
    implementation context interface
    |> Option.and_then (fun ((analysis : Driver.analysis), _) ->
        where (checked context analysis)
        |> List.filter (fun ((file : Driver.file), _) ->
            Path.equal file.path analysis.root.path)
        |> last)
    |> Option.fold ~none:declared ~some:snd
  in
  match last (in_first_file implementations) with
  | Some (_, target) -> Some target
  | None -> last (in_first_file interfaces) |> Option.map from_interface

let in_files goal context analysis where =
  let places = where (checked context analysis) in
  match goal with
  | Declaration -> declaration places
  | Definition -> definition context places where

let header_place goal ({ declared; defined } : C_headers.places) =
  match goal with
  | Declaration -> declared
  | Definition -> Option.value ~default:declared defined

(* Where the search for a definition is. In

     module twice(m : Maker) { module made = lib::apply(m, keys); }
     module a = twice(tools);

   the search for `a::made::none` goes into the body of `twice`, where `m` is
   `tools`, and from there into that of `lib::apply`, where its own parameter is
   this `m`. So what is given for a parameter is kept with the search as it was
   where that is written: there, `m` is still `tools`.

   [followed] is what led here, as files with mistakes in them can define a module
   as one another. A step from a parameter to what is given goes back to the
   [followed] of that place, as the body of one functor can be entered twice with
   other arguments. *)
type 'set search = {
  analysis : Driver.analysis;  (** the check that knows what is looked for *)
  given : 'set given list;  (** the innermost first *)
  followed : 'set;
}

and 'set given = { binding : Semantic.Instances.binding; at : 'set search }

let search_from analysis ~followed = { analysis; given = []; followed }

(* The search goes on at [into], where a step from [search] leads. What the step
   binds is known where it started, and what is bound around the functor that it
   leads to is known where that is. *)
let enter search ~into
    ({ found; bindings; bindings_around } : _ Semantic.Instances.step) =
  let known at = List.map (fun binding -> { binding; at }) in
  let given = known search bindings @ known into bindings_around in
  ({ into with given = given @ into.given }, found)

(* What the `.clm` beside [module_id]'s `.clmi` defines something as, with what a
   check of that file found: the `add` that is written there, for the `add` of a
   module that the `.clmi` only gives a module type. [find] looks for it there. *)
let defined_beside_interface context analysis module_id find =
  Symbol.Module_id.Map.find_opt module_id
    (Lazy.force (checked context analysis).modules)
  |> Option.value ~default:[]
  |> List.find_opt (fun (file : Driver.file) ->
      file.origin = Symbol.Body_id.Interface)
  |> Option.and_then (implementation context)
  |> Option.and_then (fun (beside_analysis, beside) ->
      find beside |> Option.map (fun found -> (beside_analysis, found)))

(* One step closer to the code that defines something of the module [module_id]:
   what is [given] for it if it is of a parameter, what the `.clm` has for it if it
   is of a `.clmi`, or what the module that has it is [made_from]:

     module s : Ord = int_ord;          `s::compare`, and `compare` of `int_ord` *)
let step context search module_id ~given ~beside ~made_from =
  let from_given { binding; at } =
    given binding |> Option.map (enter search ~into:at)
  in
  match List.find_map from_given search.given with
  | Some _ as found -> found
  | None -> (
      match
        defined_beside_interface context search.analysis module_id beside
      with
      | Some (analysis, step) ->
          Some (enter search ~into:{ search with analysis } step)
      | None ->
          made_from (instances context search.analysis)
          |> Option.map (enter search ~into:search))

let symbol_step context search symbol =
  step context search (Symbol.module_id symbol)
    ~given:(fun binding -> Semantic.Instances.given_for binding symbol)
    ~beside:(fun beside -> Semantic.Instances.definition_of beside symbol)
    ~made_from:(fun instances -> Semantic.Instances.made_from instances symbol)

(* The last step that has a place is the definition. *)
let rec of_symbol goal context ({ analysis; _ } as search) symbol =
  match in_function context analysis symbol with
  | Some target -> Some target
  | None -> (
      match Symbol.Map.find_opt symbol analysis.header_places with
      | Some places -> in_header (header_place goal places)
      | None -> (
          let defined =
            match goal with
            | Declaration -> None
            | Definition -> further_defined context search symbol
          in
          match defined with
          | Some target -> Some target
          | None ->
              Semantic.Instances.declared_as (instances context analysis) symbol
              |> symbol_in
              |> in_files goal context analysis))

and further_defined context search symbol =
  let search =
    { search with followed = Symbol.Set.add symbol search.followed }
  in
  match symbol_step context search symbol with
  | Some (search, found) when not (Symbol.Set.mem found search.followed) ->
      of_symbol Definition context search found
  | Some _ | None -> None

(* A module that is given a module type, or that a functor makes, is declared
   where its name is, and so is the parameter of a functor. *)
let of_instance context analysis module_ =
  Semantic.Instances.place_of (instances context analysis) module_
  |> Option.map (fun (file, (name : Token.t)) -> in_source file name.span)

let written_functor goal context analysis functor_ =
  in_files goal context analysis (fun checked ->
      Symbol.Application.Functor_map.find_opt functor_
        (Lazy.force checked.functors)
      |> Option.value ~default:[])

(* The functor in the code behind the module type that declares [functor_]. *)
let functor_step context search (functor_ : Symbol.Application.functor_) =
  step context search functor_.module_id
    ~given:(fun binding ->
      Semantic.Instances.functor_given_for binding functor_)
    ~beside:(fun beside ->
      Semantic.Instances.functor_definition_of beside functor_)
    ~made_from:(fun instances ->
      Semantic.Instances.functor_in_code instances functor_)

(* The body of a module with a module type defines the functors in the instance of
   that which it starts from. So a functor is where it is written, and only one
   that is written nowhere is looked for in what it is a copy of:

     module c : Collections {
         module sorted(e : Ord) { ... }      a copy of the one in `Collections`
     } *)
let rec functor_definition context search functor_ =
  let search, functor_ =
    Semantic.Instances.functor_in_body
      (instances context search.analysis)
      functor_
    |> Option.fold ~none:(search, functor_) ~some:(enter search ~into:search)
  in
  let search =
    {
      search with
      followed = Symbol.Application.Functor_set.add functor_ search.followed;
    }
  in
  let further (search, found) =
    if Symbol.Application.Functor_set.mem found search.followed then None
    else functor_definition context search found
  in
  match functor_step context search functor_ |> Option.and_then further with
  | Some target -> Some target
  | None -> (
      match written_functor Definition context search.analysis functor_ with
      | Some target -> Some target
      | None ->
          Semantic.Instances.functor_copied_from
            (instances context search.analysis)
            functor_
          |> Option.map (enter search ~into:search)
          |> Option.and_then further)

let of_functor goal context (analysis : Driver.analysis) functor_ =
  match goal with
  | Declaration ->
      Semantic.Instances.functor_declared_as
        (instances context analysis)
        functor_
      |> written_functor goal context analysis
  | Definition ->
      functor_definition context
        (search_from analysis ~followed:Symbol.Application.Functor_set.empty)
        functor_

let of_module_type context analysis ~name declares =
  Semantic.Module_types.written_as
    (Lazy.force (checked context analysis).module_types)
    ~name declares
  |> Option.map (fun ({ file; name; _ } : Semantic.Module_types.t) ->
      in_source file name.span)

let of_module_here goal context analysis module_ =
  match
    (Modules.header_files module_, of_instance context analysis module_)
  with
  | [], Some target -> [ target ]
  | [], None ->
      in_files goal context analysis (module_in module_) |> Option.to_list
  | files, _ ->
      List.filter_map
        (fun header ->
          in_header
            {
              file = Symbol.Header_id.file header;
              offset = Source.Offset.start_of_file;
            })
        files

let module_step context search module_ =
  step context search (Modules.id module_)
    ~given:(fun binding -> Semantic.Instances.module_given_for binding module_)
    ~beside:(fun beside ->
      Semantic.Instances.module_definition_of beside module_)
    ~made_from:(fun instances ->
      Semantic.Instances.module_made_from instances module_)

let rec of_module goal context ({ analysis; followed; _ } as search) module_ =
  match (goal, Modules.instance_id module_) with
  | Declaration, _ | Definition, None ->
      of_module_here goal context analysis module_
  | Definition, Some id when Symbol.Instance_id.Set.mem id followed ->
      of_module_here goal context analysis module_
  | Definition, Some id -> (
      let search =
        { search with followed = Symbol.Instance_id.Set.add id followed }
      in
      match module_step context search module_ with
      | Some (search, found) -> of_module goal context search found
      | None -> of_module_here goal context analysis module_)

(* The name of a member in the body that has it. A body of an application is
   the one written in the functor. One of an instance is written in a module
   type, which nothing here finds, and one of a C header is not Clam. *)
let of_member context (analysis : Driver.analysis)
    ({ body_id; name; index = _ } : Semantic.Members.declared) =
  let written =
    match Ty.Body_id.unapply body_id with
    | Some (_, in_functor) -> in_functor
    | None -> body_id
  in
  let is_of_place (file : Driver.file) =
    match Ty.Body_id.place written with
    | Top_level origin -> file.origin = origin
    | In_function -> file.origin = Implementation
  in
  let in_file (file : Driver.file) =
    Source.Offset.Map.find_opt (Ty.Body_id.start written)
      (tokens_by_start context file)
    |> Option.and_then (fun first -> Semantic.Members.name_in_body first name)
    |> Option.map (fun (name : Token.t) -> in_source file name.span)
  in
  match (Ty.Body_id.file written, Ty.Body_id.instance written) with
  | Module module_id, None ->
      Symbol.Module_id.Map.find_opt module_id
        (Lazy.force (checked context analysis).modules)
      |> Option.value ~default:[] |> List.find_opt is_of_place
      |> Option.and_then in_file
  | Module _, Some _ | Header _, _ -> None

let location (doc : Document.t) { path; text; span; written_in = _ } =
  let positions = Text_pos.make (Text_pos.encoding doc.positions) text in
  Types.Location.create ~uri:(Document.uri_of doc path)
    ~range:(Text_pos.range positions span)

let of_subject goal context analysis : Semantic.Cursor.subject -> target list =
  function
  | Symbol symbol ->
      of_symbol goal context
        (search_from analysis ~followed:Symbol.Set.empty)
        symbol
      |> Option.to_list
  | Module { module_; name = _ } ->
      of_module goal context
        (search_from analysis ~followed:Symbol.Instance_id.Set.empty)
        module_
  | Module_type { name; declares } ->
      of_module_type context analysis ~name declares |> Option.to_list
  | Functor functor_ ->
      of_functor goal context analysis functor_ |> Option.to_list
  | Member member -> of_member context analysis member |> Option.to_list

let at goal (doc : Document.t) position =
  Result.to_option doc.analysis
  |> Option.and_then (fun analysis ->
      Semantic.Cursor.at analysis (Text_pos.offset doc.positions position)
      |> Option.map (fun ({ subject; _ } : Semantic.Cursor.t) ->
          of_subject goal (context doc) analysis subject))
  |> Option.value ~default:[]
  |> List.map (location doc)
