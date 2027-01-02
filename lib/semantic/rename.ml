type file_edits = { path : Path.t; text : string; spans : Source.Span.t list }

type refusal =
  | No_name
  | Errors_in of Path.t
  | Not_checked of { path : Path.t; failure : Driver.failure }
  | In_c_header of string
  | Built_in of string
  | Outside_workspace of { word : string; module_ : Path.t }
  | Member_in_module_type of string
  | Binding_unknown of { word : string; path : Path.t }
  | Brings_in_another of {
      word : string;
      path : Path.t;
      other : Named.referent;
    }
  | Not_an_identifier of string
  | Keyword of string
  | Clashes of { word : string; new_name : string; clash : Clash.t }

let kind_of : Named.referent -> string = function
  | Symbol _ -> "entity"
  | Module _ -> "module"
  | Functor _ -> "functor"
  | Module_type _ -> "module type"
  | Member _ -> "member"

let refusal_message = function
  | No_name -> "there is no name here to rename"
  | Errors_in path ->
      Format.asprintf "cannot rename while `%a` has errors" Path.pp path
  | Not_checked { path; failure } ->
      Format.asprintf "cannot check `%a`: %s" Path.pp path failure
  | In_c_header word ->
      Format.sprintf "cannot rename `%s`, which a C header declares" word
  | Built_in word ->
      Format.sprintf "cannot rename `%s`, which the compiler declares" word
  | Outside_workspace { word; module_ } ->
      Format.asprintf
        "cannot rename `%s`, which the module `%a` declares outside the \
         workspace"
        word Path.pp module_
  | Member_in_module_type word ->
      Format.sprintf
        "cannot rename `%s`, a member of a struct that a module type declares"
        word
  | Binding_unknown { word; path } ->
      Format.asprintf
        "cannot rename `%s`: the module that binds a `%s` in `%a` is not known"
        word word Path.pp path
  | Brings_in_another { word; path; other } ->
      Format.asprintf
        "cannot rename `%s`: a `using` in `%a` also brings in the %s `%s`" word
        Path.pp path (kind_of other) word
  | Not_an_identifier name -> Format.sprintf "`%s` is not an identifier" name
  | Keyword name -> Format.sprintf "`%s` is a keyword" name
  | Clashes { word; new_name; clash } ->
      Format.sprintf "cannot rename `%s` to `%s`: %s" word new_name
        (Clash.message clash)

let check_new_name name =
  match (Lexer.run name, Token.keyword name) with
  | _, Some _ -> Error (Keyword name)
  | ( { tokens = [ { kind = Ident (Name spelled); _ }; { kind = Eof; _ } ]; _ },
      None )
    when String.equal spelled name ->
      Ok ()
  | _, None -> Error (Not_an_identifier name)

(* {1 Nodes} *)

(* The names of a module among which a name is found. *)
type namespace = Modules_and_functors | Module_types

(* What a rename changes one name of: a symbol, a member, or a name of a module,
   a functor or a module type where it is bound. Two aliases of one module are
   two nodes, as `t` of [module t = s;] in two files. *)
type node =
  | Symbol of Symbol.t
  | Member of Named.member
  | Bound of { namespace : namespace; bound_in : Modules.t; name : string }

let node_of_name ~word ({ referent; bound_in; _ } : Name.t) =
  let bound namespace =
    Option.map
      (fun bound_in -> Bound { namespace; bound_in; name = word })
      bound_in
  in
  match referent with
  | Symbol symbol -> Some (Symbol symbol)
  | Member member -> Some (Member member)
  | Module _ | Functor _ -> bound Modules_and_functors
  | Module_type _ -> bound Module_types

(* A map by node. The keys are the same in every check of the files: a symbol
   and a member by their ids, and a module that has a name among its names by
   its file or its instance, as [Modules.Module_map] has it. *)
module Node_map = struct
  type 'a t = {
    referents : 'a Named.Referent_map.t;
    modules : 'a String.Map.t Modules.Module_map.t;
    module_types : 'a String.Map.t Modules.Module_map.t;
  }

  let empty =
    {
      referents = Named.Referent_map.empty;
      modules = Modules.Module_map.empty;
      module_types = Modules.Module_map.empty;
    }

  let names namespace t =
    match namespace with
    | Modules_and_functors -> t.modules
    | Module_types -> t.module_types

  let find_opt node t =
    match node with
    | Symbol symbol -> Named.Referent_map.find_opt (Symbol symbol) t.referents
    | Member member -> Named.Referent_map.find_opt (Member member) t.referents
    | Bound { namespace; bound_in; name } ->
        Modules.Module_map.find_opt bound_in (names namespace t)
        |> Option.and_then (String.Map.find_opt name)

  let mem node t = Option.is_some (find_opt node t)

  let add node value t =
    match node with
    | Symbol symbol ->
        {
          t with
          referents = Named.Referent_map.add (Symbol symbol) value t.referents;
        }
    | Member member ->
        {
          t with
          referents = Named.Referent_map.add (Member member) value t.referents;
        }
    | Bound { namespace; bound_in; name } -> (
        let by_name =
          Modules.Module_map.find_opt bound_in (names namespace t)
          |> Option.value ~default:String.Map.empty
          |> String.Map.add name value
        in
        let map = Modules.Module_map.add bound_in by_name (names namespace t) in
        match namespace with
        | Modules_and_functors -> { t with modules = map }
        | Module_types -> { t with module_types = map })
end

(* The nodes that [declared] and [other] have by one name: each symbol of the
   first with the one of its name in the second, and so for the modules, the
   functors and the module types. *)
let same_names ~loaded ({ declared; other; path = _ } : Modules.paired) =
  let symbols =
    Modules.entities declared
    |> List.filter_map (fun ({ symbol; _ } : Modules.entity) ->
        match Modules.find (Symbol.name symbol) other with
        | Some (Known counterpart)
          when not (Symbol.equal symbol counterpart.symbol) ->
            Some (Symbol symbol, Symbol counterpart.symbol)
        | Some (Known _ | Unknown | Unusable _) | None -> None)
  in
  let bound namespace names has =
    List.filter_map
      (fun name ->
        if has name other then
          Some
            ( Bound { namespace; bound_in = declared; name },
              Bound { namespace; bound_in = other; name } )
        else None)
      names
  in
  let is_known = function
    | Some (Modules.Known _) -> true
    | Some (Unknown | Unusable _) | None -> false
  in
  symbols
  @ bound Modules_and_functors (Modules.module_names declared) (fun name m ->
      is_known (Modules.find_module ~loaded name m))
  @ bound Module_types
      (List.map (fun (name, _) -> name) (Modules.known_module_types declared))
      (fun name m -> is_known (Modules.find_module_type name m))

(* {1 The search} *)

type state = {
  word : string;
  adjacent : node list Node_map.t;
  renamed : unit Node_map.t;  (** the nodes of the rename so far *)
  modules_reached : Path.Set.t;
      (** the modules whose files and includers are in [files] *)
  files : Path.Set.t;  (** each file to check, by its canonical path *)
  to_check : Workspace.open_file list;
  checked : Driver.analysis list;
}

let module_id_of = function
  | Symbol symbol -> Symbol.module_id symbol
  | Member { body_id; _ } -> Symbol.Body_id.module_id body_id
  | Bound { bound_in; _ } -> Modules.id bound_in

let add_file workspace (file : Workspace.open_file) st =
  let canonical = Workspace.canonical workspace file.path in
  if Path.Set.mem canonical st.files then st
  else
    {
      st with
      files = Path.Set.add canonical st.files;
      to_check = file :: st.to_check;
    }

(* Adds the files of [module_] to those to check, and those that include it,
   directly or through others, as only they can name what it declares. *)
let rec reach_module workspace module_ st =
  if Path.Set.mem module_ st.modules_reached then st
  else
    let st =
      { st with modules_reached = Path.Set.add module_ st.modules_reached }
    in
    let st =
      List.fold_left
        (fun st file -> add_file workspace file st)
        st
        (Workspace.files_of_module workspace module_)
    in
    List.fold_left
      (fun st (file : Workspace.open_file) ->
        add_file workspace file st
        |> reach_module workspace (Workspace.module_of workspace file.path))
      st
      (Workspace.including workspace module_)

(* The module that declares [node], unless it is a C header or the compiler,
   whose files are not the user's. It reads no file. *)
let module_of_node ~word node =
  let module_id = module_id_of node in
  if Symbol.Module_id.equal module_id Symbol.Module_id.c then
    Error (In_c_header word)
  else
    match Symbol.Module_id.file module_id with
    | None -> Error (Built_in word)
    | Some module_ -> Ok module_

(* The module of [node], if a rename can change the files that declare it. *)
let module_to_rename workspace ~word node =
  Result.bind (module_of_node ~word node) (fun module_ ->
      match Workspace.files_of_module workspace module_ with
      | [] -> Error (Outside_workspace { word; module_ })
      | _ :: _ -> Ok module_)

(* Adds [nodes] to the rename, with each node that is linked to one of them, and
   the files that can name them. *)
let rec rename_nodes workspace nodes st =
  match nodes with
  | [] -> Ok st
  | node :: rest when Node_map.mem node st.renamed ->
      rename_nodes workspace rest st
  | node :: rest -> (
      match module_to_rename workspace ~word:st.word node with
      | Error refusal -> Error refusal
      | Ok module_ ->
          let st =
            { st with renamed = Node_map.add node () st.renamed }
            |> reach_module workspace module_
          in
          let linked =
            Node_map.find_opt node st.adjacent |> Option.value ~default:[]
          in
          rename_nodes workspace (List.rev_append linked rest) st)

let add_adjacent from into adjacent =
  Node_map.add from
    (into :: (Node_map.find_opt from adjacent |> Option.value ~default:[]))
    adjacent

(* Links [a] and [b], and renames one with the other. *)
let link workspace st (a, b) =
  Result.bind st (fun st ->
      let st =
        { st with adjacent = add_adjacent a b st.adjacent |> add_adjacent b a }
      in
      match (Node_map.mem a st.renamed, Node_map.mem b st.renamed) with
      | true, false -> rename_nodes workspace [ b ] st
      | false, true -> rename_nodes workspace [ a ] st
      | true, true | false, false -> Ok st)

let has_errors (analysis : Driver.analysis) =
  List.exists Source.Diagnostic.is_error analysis.diagnostics

(* Checks each file that can name what is renamed, and follows the links that
   it gives, until there is no file left. *)
let rec check_files workspace st =
  match st.to_check with
  | [] -> Ok st
  | file :: to_check -> (
      let st = { st with to_check } in
      match Workspace.analysis workspace file.path with
      | Error failure -> Error (Not_checked { path = file.path; failure })
      | Ok analysis when has_errors analysis -> Error (Errors_in file.path)
      | Ok analysis ->
          Instances.matched_by_name ~loaded:analysis.loaded analysis.root
          |> List.concat_map (same_names ~loaded:analysis.loaded)
          |> List.fold_left (link workspace)
               (Ok { st with checked = analysis :: st.checked })
          |> fun st -> Result.bind st (check_files workspace))

(* The names spelled [word] in the root of [analysis], with the names of one
   token together: a name of a `using` stands for each thing that it brings in,
   and those names are next to each other in [Name.spelled]. *)
let tokens_spelled analysis word =
  List.fold_right
    (fun (name : Name.t) tokens ->
      match tokens with
      | (first :: _ as same_token) :: rest
        when Source.Span.equal (first : Name.t).span name.span ->
          (name :: same_token) :: rest
      | _ -> [ name ] :: tokens)
    (Name.spelled analysis word)
    []

(* [f] of each item of [items], or the first error that it gives. *)
let map_all f items =
  List.fold_right
    (fun item mapped ->
      Result.bind (f item) (fun value ->
          Result.map (fun rest -> value :: rest) mapped))
    items (Ok [])

(* Whether the rename changes the token of [names], which stand for the things
   of one token. It is refused if one of them is a name of a module whose
   binding is not known, as that could be renamed, or if the token stands for a
   thing that is renamed and one that is not. *)
let changes_token { word; renamed; _ } path (names : Name.t list) =
  let renamed_or_not (name : Name.t) =
    match node_of_name ~word name with
    | Some node -> Ok (name, Node_map.mem node renamed)
    | None -> Error (Binding_unknown { word; path })
  in
  Result.bind (map_all renamed_or_not names) (fun names ->
      match List.partition (fun (_, is_renamed) -> is_renamed) names with
      | [], _ -> Ok false
      | _ :: _, [] -> Ok true
      | _ :: _, ((other : Name.t), _) :: _ ->
          Error (Brings_in_another { word; path; other = other.referent }))

let spans_renamed st (analysis : Driver.analysis) =
  tokens_spelled analysis st.word
  |> map_all (fun names ->
      Result.map
        (fun changes ->
          match (changes, names) with
          | true, (first : Name.t) :: _ -> Some first.span
          | true, [] | false, _ -> None)
        (changes_token st analysis.root.path names))
  |> Result.map (List.filter_map Fun.id)

(* A file that the rename checked, and the names that it changes there, which
   can be none. *)
type renamed_file = { checked : Driver.analysis; spans : Source.Span.t list }

let renamed_files (st : state) =
  List.rev st.checked
  |> map_all (fun checked ->
      Result.map (fun spans -> { checked; spans }) (spans_renamed st checked))

let edits files =
  List.filter_map
    (fun { checked = { root; _ }; spans } ->
      match spans with
      | [] -> None
      | _ :: _ -> Some { path = root.path; text = root.text; spans })
    files

(* {1 The new name} *)

(* Checks each of [files] again with [new_name] in the place of the names that
   the rename changes, and refuses it if that changes more than the spelling. A
   file where no name changes is checked too, as the new name can hide one
   there, or clash with it. *)
let check_clashes workspace ~word ~new_name files =
  let replaced =
    List.map
      (fun { checked = { root; _ }; spans } ->
        Replaced.make ~text:root.text ~spans ~by:new_name)
      files
  in
  let edited =
    List.map2
      (fun { checked = { root; _ }; _ } replaced : Workspace.open_file ->
        { path = root.path; text = Replaced.text replaced })
      files replaced
  in
  let paths = List.map (fun (file : Workspace.open_file) -> file.path) edited in
  List.combine files replaced
  |> List.map2
       (fun after ({ checked; _ }, replaced) ->
         match after with
         | Error failure ->
             Error (Not_checked { path = checked.root.path; failure })
         | Ok after -> Ok ({ before = checked; after; replaced } : Clash.file))
       (Workspace.check_edited workspace edited paths)
  |> map_all Fun.id
  |> fun files ->
  Result.bind files (fun files ->
      match Clash.find ~new_name files with
      | None -> Ok ()
      | Some clash -> Error (Clashes { word; new_name; clash }))

(* Whether [offset] is in the braces of a function of the root. *)
let is_in_function_body (analysis : Driver.analysis) offset =
  Cst.Node.token_at_offset offset (Ast.syntax analysis.root.tree)
  |> Option.exists (fun token ->
      Cst.Node.token_ancestors token
      |> List.exists (fun node ->
          match Ast.decl node with
          | Some (Decl_fn decl) ->
              Option.and_then Ast.span (Ast.Fn_decl.body decl)
              |> Option.exists (fun body -> Source.Span.contains body offset)
          | Some
              ( Decl_type _ | Decl_var _ | Decl_static_assert _ | Decl_macro _
              | Decl_attr _ | Decl_module _ | Decl_module_type _ | Decl_using _
              | Decl_error _ )
          | None ->
              false))

(* Whether [referent] is declared in the body of a function of the root, which
   is then the one file that its name matters to. A parameter is not: where a
   module is matched against a module type, its functions must name their
   parameters as the module type does, and that can be in another file. *)
let is_local (analysis : Driver.analysis) referent =
  Named.places (Lazy.force analysis.root.named) referent
  |> List.exists (fun ({ span; written_in } : Named.place) ->
      match written_in with
      | In_function -> is_in_function_body analysis span.start
      | In_module | In_module_type -> false)

let is_member_in_module_type = function
  | Member { body_id; _ } -> (
      Option.is_some (Symbol.Body_id.instance body_id)
      ||
      match Named.body_written_in body_id with
      | In_module_type -> true
      | In_function | In_module -> false)
  | Symbol _ | Bound _ -> false

(* Where the node of a seed can be named. *)
type scope =
  | Its_file  (** a name that the body of a function declares *)
  | Including_files  (** the files of its module and those that include it *)

(* The name that a rename starts from, and the node that it changes. *)
type seed = {
  analysis : Driver.analysis;  (** of the file that has the name *)
  word : string;
  span : Source.Span.t;
  node : node;
  scope : scope;
}

(* The seed of [name], the one name at an offset in the file at [path], if the
   name and its file alone do not refuse the rename. Whether its module is in
   the workspace is left to [rename_nodes], as to know it reads every module
   file of the workspace. *)
let seed_of_name path (analysis : Driver.analysis) ~word (name : Name.t) =
  let seed node scope = { analysis; word; span = name.span; node; scope } in
  if has_errors analysis then Error (Errors_in path)
  else
    match node_of_name ~word name with
    | None -> Error (Binding_unknown { word; path })
    | Some node when is_member_in_module_type node ->
        Error (Member_in_module_type word)
    | Some node when is_local analysis name.referent -> Ok (seed node Its_file)
    | Some node ->
        Result.map
          (fun _module -> seed node Including_files)
          (module_of_node ~word node)

let seed_at workspace path offset =
  match Workspace.analysis workspace path with
  | Error failure -> Error (Not_checked { path; failure })
  | Ok analysis -> (
      match (Name.at analysis offset, Name.word_at analysis offset) with
      | [ name ], Some word -> seed_of_name path analysis ~word name
      | _ :: (other : Name.t) :: _, Some word ->
          Error (Brings_in_another { word; path; other = other.referent })
      | [], _ | _ :: _, None -> Error No_name)

let prepare workspace path offset =
  Result.map (fun { span; _ } -> span) (seed_at workspace path offset)

let from_seed workspace path { analysis; word; node; scope; span = _ } =
  let root : Workspace.open_file = { path; text = analysis.root.text } in
  let start =
    {
      word;
      adjacent = Node_map.empty;
      renamed = Node_map.empty;
      modules_reached = Path.Set.empty;
      files = Path.Set.empty;
      to_check = [];
      checked = [];
    }
    |> add_file workspace root
  in
  match scope with
  | Its_file -> Ok { start with renamed = Node_map.add node () start.renamed }
  | Including_files -> rename_nodes workspace [ node ] start

let at workspace path offset ~new_name =
  Result.bind (check_new_name new_name) @@ fun () ->
  Result.bind (seed_at workspace path offset) @@ fun seed ->
  Result.bind (from_seed workspace path seed) @@ fun start ->
  Result.bind (check_files workspace start) @@ fun st ->
  Result.bind (renamed_files st) @@ fun files ->
  check_clashes workspace ~word:seed.word ~new_name files
  |> Result.map (fun () -> edits files)
