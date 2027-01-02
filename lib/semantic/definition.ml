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
let in_header workspace ({ file; offset } : C_include.place) =
  Workspace.header_text workspace file
  |> Option.map (fun text ->
      {
        path = file;
        text;
        span = Source.Span.make offset offset;
        written_in = C_header;
      })

let in_sources = List.map (fun (file, span) -> (file, in_source file span))

let instances workspace analysis =
  Check_index.instances (Workspace.index workspace analysis)

(* [implementation workspace interface] is the check of the [.clm] beside
   [interface], with what it defines the modules and the functors of [interface]
   as. *)
let implementation workspace (interface : Driver.file) =
  Workspace.implementation workspace interface
  |> Option.map (fun analysis ->
      ( analysis,
        Check_index.beside_interface (Workspace.index workspace analysis) ))

(* A name that is declared in a function: a variable, a parameter, a type or an
   enumerator. *)
let in_function (analysis : Driver.analysis) symbol =
  Named.places (Lazy.force analysis.root.named) (Symbol symbol)
  |> List.find_map (fun ({ span; written_in } : Named.place) ->
      match written_in with
      | In_function -> Some (in_source analysis.root span)
      | In_module | In_module_type -> None)

let first = function [] -> None | found :: _ -> Some found
let last found = first (List.rev found)

let declared_in referent checked =
  in_sources (Check_index.declared checked referent)

(* The start of each file of [module_], or of the module that it is another
   name for, as `again` is for `order` in [module type S { module again = order; }]. *)
let module_in ~loaded module_ checked =
  Check_index.files_of_module checked
    (Modules.id (Modules.aliased ~loaded module_))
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
let definition workspace places where =
  let interfaces, implementations = List.partition is_interface places in
  let from_interface (interface, declared) =
    implementation workspace interface
    |> Option.and_then (fun ((analysis : Driver.analysis), _) ->
        where (Workspace.index workspace analysis)
        |> List.filter (fun ((file : Driver.file), _) ->
            Path.equal file.path analysis.root.path)
        |> last)
    |> Option.fold ~none:declared ~some:snd
  in
  match last (in_first_file implementations) with
  | Some (_, target) -> Some target
  | None -> last (in_first_file interfaces) |> Option.map from_interface

let in_files goal workspace analysis where =
  let places = where (Workspace.index workspace analysis) in
  match goal with
  | Declaration -> declaration places
  | Definition -> definition workspace places where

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
let defined_beside_interface workspace analysis module_id find =
  Check_index.files_of_module (Workspace.index workspace analysis) module_id
  |> List.find_opt (fun (file : Driver.file) ->
      file.origin = Symbol.Body_id.Interface)
  |> Option.and_then (implementation workspace)
  |> Option.and_then (fun (beside_analysis, beside) ->
      find beside |> Option.map (fun found -> (beside_analysis, found)))

(* One step closer to the code that defines something of the module [module_id]:
   what is [given] for it if it is of a parameter, what the `.clm` has for it if it
   is of a `.clmi`, or what the module that has it is [made_from]:

     module s : Ord = int_ord;          `s::compare`, and `compare` of `int_ord` *)
let step workspace search module_id ~given ~beside ~made_from =
  let from_given { binding; at } =
    given binding |> Option.map (enter search ~into:at)
  in
  match List.find_map from_given search.given with
  | Some _ as found -> found
  | None -> (
      match
        defined_beside_interface workspace search.analysis module_id beside
      with
      | Some (analysis, step) ->
          Some (enter search ~into:{ search with analysis } step)
      | None ->
          made_from (instances workspace search.analysis)
          |> Option.map (enter search ~into:search))

let symbol_step workspace search symbol =
  step workspace search (Symbol.module_id symbol)
    ~given:(fun binding -> Instances.given_for binding symbol)
    ~beside:(fun beside -> Instances.definition_of beside symbol)
    ~made_from:(fun instances -> Instances.made_from instances symbol)

(* The last step that has a place is the definition. *)
let rec of_symbol goal workspace ({ analysis; _ } as search) symbol =
  match in_function analysis symbol with
  | Some target -> Some target
  | None -> (
      match Symbol.Map.find_opt symbol analysis.header_places with
      | Some places -> in_header workspace (header_place goal places)
      | None -> (
          let defined =
            match goal with
            | Declaration -> None
            | Definition -> further_defined workspace search symbol
          in
          match defined with
          | Some target -> Some target
          | None ->
              Symbol
                (Instances.declared_as (instances workspace analysis) symbol)
              |> declared_in
              |> in_files goal workspace analysis))

and further_defined workspace search symbol =
  let search =
    { search with followed = Symbol.Set.add symbol search.followed }
  in
  match symbol_step workspace search symbol with
  | Some (search, found) when not (Symbol.Set.mem found search.followed) ->
      of_symbol Definition workspace search found
  | Some _ | None -> None

(* The first name that declares [module_], as the table of each file notes
   it, after what it is made from if it has no name of its own. A module that
   is written in braces, that is given a module type, or that a functor makes
   is declared where its name is, and so is the parameter of a functor. An
   alias declares nothing. [name] is what the module is called where the
   search started. *)
let rec of_instance workspace (analysis : Driver.analysis) ~name module_ =
  match Instances.base_of_nameless (instances workspace analysis) module_ with
  | Some base -> of_instance workspace analysis ~name base
  | None ->
      declared_in
        (Module { name; module_ })
        (Workspace.index workspace analysis)
      |> first |> Option.map snd

let written_functor goal workspace analysis functor_ =
  in_files goal workspace analysis (declared_in (Functor functor_))

(* The functor in the code behind the module type that declares [functor_]. *)
let functor_step workspace search (functor_ : Symbol.Application.functor_) =
  step workspace search functor_.module_id
    ~given:(fun binding -> Instances.functor_given_for binding functor_)
    ~beside:(fun beside -> Instances.functor_definition_of beside functor_)
    ~made_from:(fun instances -> Instances.functor_in_code instances functor_)

(* The body of a module with a module type defines the functors in the instance of
   that which it starts from. So a functor is where it is written, and only one
   that is written nowhere is looked for in what it is a copy of:

     module c : Collections {
         module sorted(e : Ord) { ... }      a copy of the one in `Collections`
     } *)
let rec functor_definition workspace search functor_ =
  let search, functor_ =
    Instances.functor_in_body (instances workspace search.analysis) functor_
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
    else functor_definition workspace search found
  in
  match functor_step workspace search functor_ |> Option.and_then further with
  | Some target -> Some target
  | None -> (
      match written_functor Definition workspace search.analysis functor_ with
      | Some target -> Some target
      | None ->
          Instances.functor_copied_from
            (instances workspace search.analysis)
            functor_
          |> Option.map (enter search ~into:search)
          |> Option.and_then further)

let of_functor goal workspace (analysis : Driver.analysis) functor_ =
  match goal with
  | Declaration ->
      Instances.functor_declared_as (instances workspace analysis) functor_
      |> written_functor goal workspace analysis
  | Definition ->
      functor_definition workspace
        (search_from analysis ~followed:Symbol.Application.Functor_set.empty)
        functor_

(* The first name that declares the module type [declares], as the table of
   each file notes it. A module type of an instance, as the `Step` of `one`
   after [module one : Counter { ... }], has none, and is found as the one in
   what the instance is made from. Another name for a module type, as `Again`
   in `module type Again = Counter;`, declares nothing. *)
let rec of_module_type workspace analysis ~name declares =
  match
    Instances.module_type_in_base (instances workspace analysis) declares
  with
  | Some base -> of_module_type workspace analysis ~name base
  | None ->
      declared_in
        (Module_type { name; declares })
        (Workspace.index workspace analysis)
      |> first |> Option.map snd

let of_file goal workspace (analysis : Driver.analysis) module_ =
  in_files goal workspace analysis (module_in ~loaded:analysis.loaded module_)
  |> Option.to_list

(* Where [module_] is declared: at the start of its file, and not where it is
   included, at that of its C headers, or at the first name that declares it.
   It is [None] for a module of an instance that no name declares, as the body
   in braces of `module one : Counter { ... }`, or the `cell(ints)` of
   `module b : Counter = cell(ints);`: users see `one` and `b` as the instance
   of `Counter`, which the name declares. *)
let of_module_here goal workspace (analysis : Driver.analysis) ~name module_ =
  let module_ = Modules.aliased ~loaded:analysis.loaded module_ in
  match (Modules.header_files module_, Modules.instance_id module_) with
  | [], Some _ ->
      of_instance workspace analysis ~name module_
      |> Option.map (fun target -> [ target ])
  | [], None -> Some (of_file goal workspace analysis module_)
  | files, _ ->
      Some
        (List.filter_map
           (fun header ->
             in_header workspace
               {
                 file = Symbol.Header_id.file header;
                 offset = Source.Offset.start_of_file;
               })
           files)

let module_step workspace search module_ =
  step workspace search (Modules.id module_)
    ~given:(fun binding -> Instances.module_given_for binding module_)
    ~beside:(fun beside -> Instances.module_definition_of beside module_)
    ~made_from:(fun instances -> Instances.module_made_from instances module_)

(* The last step towards the code of [module_] that has a place. The code of
   `one` above, its body, has none, so the definition of `one` is its name.
   Another name for a module, as `inner` of `module inner = t;`, is followed
   from the module that it names, so that it is defined where `t` is. *)
let rec of_module goal workspace ({ analysis; followed; _ } as search) ~name
    module_ =
  let module_ = Modules.aliased ~loaded:analysis.loaded module_ in
  let here () = of_module_here goal workspace analysis ~name module_ in
  match (goal, Modules.instance_id module_) with
  | Declaration, _ | Definition, None -> here ()
  | Definition, Some id when Symbol.Instance_id.Set.mem id followed -> here ()
  | Definition, Some id -> (
      let search =
        { search with followed = Symbol.Instance_id.Set.add id followed }
      in
      match
        module_step workspace search module_
        |> Option.and_then (fun (search, found) ->
            of_module goal workspace search ~name found)
      with
      | Some targets -> Some targets
      | None -> here ())

(* The name of a member in the body that has it. A body of an application is
   the one written in the functor. One of an instance is written in a module
   type, which nothing here finds, and one of a C header is not Clam. *)
let of_member workspace (analysis : Driver.analysis)
    ({ body_id; index } : Named.member) =
  let written =
    match Ty.Body_id.unapply body_id with
    | Some (_, in_functor) -> in_functor
    | None -> body_id
  in
  let is_of_place (place : Ty.Body_id.place) (file : Driver.file) =
    match place with
    | Top_level origin | In_function origin -> file.origin = origin
  in
  let checked = Workspace.index workspace analysis in
  let in_file (file : Driver.file) =
    Named.places (Lazy.force file.named) (Member { body_id = written; index })
    |> first
    |> Option.map (fun ({ span; _ } : Named.place) -> in_source file span)
  in
  match (Ty.Body_id.position written, Ty.Body_id.instance written) with
  | Written { place; start = _ }, None ->
      Check_index.files_of_module checked (Ty.Body_id.module_id written)
      |> List.find_opt (is_of_place place)
      |> Option.and_then in_file
  | Written _, Some _ | C_declaration _, _ -> None

let of_referent goal workspace analysis : Named.referent -> target list =
  function
  | Symbol symbol ->
      of_symbol goal workspace
        (search_from analysis ~followed:Symbol.Set.empty)
        symbol
      |> Option.to_list
  | Module { module_; name } ->
      of_module goal workspace
        (search_from analysis ~followed:Symbol.Instance_id.Set.empty)
        ~name module_
      |> Option.fold
           ~none:(of_file goal workspace analysis module_)
           ~some:Fun.id
  | Module_type { name; declares } ->
      of_module_type workspace analysis ~name declares |> Option.to_list
  | Functor functor_ ->
      of_functor goal workspace analysis functor_ |> Option.to_list
  | Member member -> of_member workspace analysis member |> Option.to_list

let at goal workspace path offset =
  match Workspace.analysis workspace path with
  | Ok analysis ->
      Name.at analysis offset
      |> List.concat_map (fun ({ referent; _ } : Name.t) ->
          of_referent goal workspace analysis referent)
  | Error _ -> []
