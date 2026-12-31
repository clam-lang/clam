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
        |> Option.and_then (fun (analysis : Driver.analysis) ->
            last (find analysis.root))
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

and 'set given = { binding : Instances.binding; at : 'set search }

let search_from analysis ~followed = { analysis; given = []; followed }

(* The search goes on at [into], where a step from [search] leads. What the step
   binds is known where it started, and what is bound around the functor that it
   leads to is known where that is. *)
let enter search ~into ({ found; bindings; bindings_around } : _ Instances.step)
    =
  let known at = List.map (fun binding -> { binding; at }) in
  let given = known search bindings @ known into bindings_around in
  ({ into with given = given @ into.given }, found)

(* What the `.clm` beside [module_id]'s `.clmi` defines something as, with what a
   check of that file found: the `add` that is written there, for the `add` of a
   module that the `.clmi` only gives a module type. [find] looks for it there. *)
let defined_beside_interface doc (analysis : Driver.analysis) module_id find =
  let interfaces, _ = split analysis.files in
  List.find_opt
    (fun ({ names; _ } : Driver.file) ->
      Symbol.Module_id.equal (Modules.id names) module_id)
    interfaces
  |> Option.and_then (Document.implementation doc)
  |> Option.and_then (fun (beside : Driver.analysis) ->
      find beside.root |> Option.map (fun found -> (beside, found)))

(* One step closer to the code that defines something of the module [module_id]:
   what is [given] for it if it is of a parameter, what the `.clm` has for it if it
   is of a `.clmi`, or what the module that has it is [made_from]:

     module s : Ord = int_ord;          `s::compare`, and `compare` of `int_ord` *)
let step doc search module_id ~given ~beside ~made_from =
  let from_given { binding; at } =
    given binding |> Option.map (enter search ~into:at)
  in
  match List.find_map from_given search.given with
  | Some _ as found -> found
  | None -> (
      match defined_beside_interface doc search.analysis module_id beside with
      | Some (analysis, step) ->
          Some (enter search ~into:{ search with analysis } step)
      | None ->
          made_from (Instances.in_files search.analysis.files)
          |> Option.map (enter search ~into:search))

let symbol_step doc search symbol =
  step doc search (Symbol.module_id symbol)
    ~given:(fun binding -> Instances.given_for binding symbol)
    ~beside:(fun file -> Instances.definition_of file symbol)
    ~made_from:(fun instances -> Instances.made_from instances symbol)

(* The last step that has a place is the definition. *)
let rec of_symbol goal doc ({ analysis; _ } as search) symbol =
  match in_function analysis symbol with
  | Some target -> Some target
  | None -> (
      match Symbol.Map.find_opt symbol analysis.header_places with
      | Some places -> in_header (header_place goal places)
      | None -> (
          let defined =
            match goal with
            | Declaration -> None
            | Definition -> further_defined doc search symbol
          in
          match defined with
          | Some target -> Some target
          | None ->
              Instances.declared_as (Instances.in_files analysis.files) symbol
              |> symbol_in |> in_files goal doc analysis))

and further_defined doc search symbol =
  let search =
    { search with followed = Symbol.Set.add symbol search.followed }
  in
  match symbol_step doc search symbol with
  | Some (search, found) when not (Symbol.Set.mem found search.followed) ->
      of_symbol Definition doc search found
  | Some _ | None -> None

(* A module that is given a module type, or that a functor makes, is declared
   where its name is, and so is the parameter of a functor. *)
let of_instance (analysis : Driver.analysis) module_ =
  Instances.place_of (Instances.in_files analysis.files) module_
  |> Option.map (fun (file, (name : Token.t)) -> in_source file name.span)

let written_functor goal doc (analysis : Driver.analysis) functor_ =
  in_files goal doc analysis (fun file ->
      Functors.in_file functor_ file
      |> List.map (fun ({ file; name; _ } : Functors.t) ->
          in_source file name.span))

(* The functor in the code behind the module type that declares [functor_]. *)
let functor_step doc search (functor_ : Symbol.Application.functor_) =
  step doc search functor_.module_id
    ~given:(fun binding -> Instances.functor_given_for binding functor_)
    ~beside:(fun file -> Instances.functor_definition_of file functor_)
    ~made_from:(fun instances -> Instances.functor_in_code instances functor_)

(* The body of a module with a module type defines the functors in the instance of
   that which it starts from. So a functor is where it is written, and only one
   that is written nowhere is looked for in what it is a copy of:

     module c : Collections {
         module sorted(e : Ord) { ... }      a copy of the one in `Collections`
     } *)
let rec functor_definition doc search functor_ =
  let search, functor_ =
    Instances.functor_in_body
      (Instances.in_files search.analysis.files)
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
    else functor_definition doc search found
  in
  match functor_step doc search functor_ |> Option.and_then further with
  | Some target -> Some target
  | None -> (
      match written_functor Definition doc search.analysis functor_ with
      | Some target -> Some target
      | None ->
          Instances.functor_copied_from
            (Instances.in_files search.analysis.files)
            functor_
          |> Option.map (enter search ~into:search)
          |> Option.and_then further)

let of_functor goal doc (analysis : Driver.analysis) functor_ =
  match goal with
  | Declaration ->
      Instances.functor_declared_as (Instances.in_files analysis.files) functor_
      |> written_functor goal doc analysis
  | Definition ->
      functor_definition doc
        (search_from analysis ~followed:Symbol.Application.Functor_set.empty)
        functor_

let of_module_type (analysis : Driver.analysis) ~name declares =
  Module_types.written_as analysis.files
    (Instances.in_files analysis.files)
    ~name declares
  |> Option.map (fun ({ file; name; _ } : Module_types.t) ->
      in_source file name.span)

let of_module_here goal doc analysis module_ =
  match (Modules.header_files module_, of_instance analysis module_) with
  | [], Some target -> [ target ]
  | [], None -> in_files goal doc analysis (module_in module_) |> Option.to_list
  | files, _ ->
      List.filter_map
        (fun header ->
          in_header { file = Symbol.Header_id.file header; offset = 0 })
        files

let module_step doc search module_ =
  step doc search (Modules.id module_)
    ~given:(fun binding -> Instances.module_given_for binding module_)
    ~beside:(fun file -> Instances.module_definition_of file module_)
    ~made_from:(fun instances -> Instances.module_made_from instances module_)

let rec of_module goal doc ({ analysis; followed; _ } as search) module_ =
  match (goal, Modules.instance_id module_) with
  | Declaration, _ | Definition, None ->
      of_module_here goal doc analysis module_
  | Definition, Some id when Symbol.Instance_id.Set.mem id followed ->
      of_module_here goal doc analysis module_
  | Definition, Some id -> (
      let search =
        { search with followed = Symbol.Instance_id.Set.add id followed }
      in
      match module_step doc search module_ with
      | Some (search, found) -> of_module goal doc search found
      | None -> of_module_here goal doc analysis module_)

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
              of_symbol goal doc
                (search_from analysis ~followed:Symbol.Set.empty)
                symbol
              |> Option.to_list
          | Module { module_; name = _ } ->
              of_module goal doc
                (search_from analysis ~followed:Symbol.Instance_id.Set.empty)
                module_
          | Module_type { name; declares } ->
              of_module_type analysis ~name declares |> Option.to_list
          | Functor functor_ ->
              of_functor goal doc analysis functor_ |> Option.to_list))
  |> Option.value ~default:[]
  |> List.map (location doc)
