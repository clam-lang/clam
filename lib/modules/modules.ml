include Modules_intf.Types
module File_path = Path
open Ast
module Diagnostic = Source.Diagnostic
module Module_id = Symbol.Module_id
module Names = String.Map

type 'a named = { entry : 'a entry; span : Source.Span.t }

type t = {
  id : Module_id.t;
  header_files : File_path.t list;
  entities : entity entry Names.t;
  modules : t entry Names.t;
  tags : tag Names.t;
  unusable_macros : unusable_macro Names.t;
  used : used;  (** by its own file, and not seen by other modules *)
  next_index : int;
}

and used = {
  named_entities : entity named Names.t;
  named_modules : t named Names.t;
  opened : opened list;  (** in the order they are written *)
}

and opened = { path : string; contents : t option }
(** [contents] is [None] when the module has been reported. *)

let nothing_used =
  { named_entities = Names.empty; named_modules = Names.empty; opened = [] }

let id m = m.id
let header_files m = m.header_files
let find name m = Names.find_opt name m.entities
let find_module name m = Names.find_opt name m.modules
let next_index m = m.next_index

(** Where a name that the module declares itself was declared. *)
type earlier = Declared_at of Source.Span.t | In_interface

type taken = {
  entity : string -> earlier option;
  module_ : string -> earlier option;
}
(** What the module declares itself, which a [using] cannot name again. *)

type file_kind = Interface | Implementation

(* What a declaration does for its name. *)
type role =
  | Declares
  | Defines
  | Declares_extern  (** the definition is a C symbol's *)

type declared = { role : role; kind : entity_kind; span : Source.Span.t }

type state = {
  module_ : t;
  file_kind : file_kind;
  declared : declared Names.t;  (** by this file, so far *)
  declared_modules : Source.Span.t Names.t;
  module_names : Source.Span.t Names.t;
      (** where the whole file first gives each name that a module can have *)
  diagnostics : Diagnostic.t list;  (** the last one first *)
}

let report diagnostic st =
  { st with diagnostics = diagnostic :: st.diagnostics }

let not_implemented span what = report (Diagnostic.not_implemented span what)

let not_implemented_node node what st =
  match span node with Some span -> not_implemented span what st | None -> st

let pp_kind ppf = function
  | Function -> Format.pp_print_string ppf "a function"
  | Variable -> Format.pp_print_string ppf "a variable"
  | Type -> Format.pp_print_string ppf "a type"
  | Constant -> Format.pp_print_string ppf "a constant"

(* Diagnostics *)

let declared_twice name span ~earlier =
  Diagnostic.redeclared ~what:"name" name span ~earlier

let supplied_by_interface name span =
  Diagnostic.error span ~label:"defined again here"
    (Format.asprintf "`%s` is already defined by the module's interface" name)

let extern_not_in_interface name span =
  Diagnostic.error span ~label:"not `extern` in the interface"
    ~notes:
      [
        Note "modules that see only the interface need to know it is C's";
        Help "declare it `extern` in the interface too";
      ]
    (Format.asprintf "`%s` is `extern` here but not in the module's interface"
       name)

let extern_only_in_interface name span =
  Diagnostic.error span ~label:"not `extern` here"
    ~notes:
      [
        Note "modules that see only the interface take it to be C's";
        Help
          "declare it `extern` here too, or remove `extern` from the interface";
      ]
    (Format.asprintf "`%s` is `extern` in the module's interface but not here"
       name)

let kind_differs name span ~interface_kind =
  Diagnostic.error span
    ~label:(Format.asprintf "expected %a" pp_kind interface_kind)
    (Format.asprintf "`%s` is declared as %a in the module's interface" name
       pp_kind interface_kind)

let never_defined name span =
  Diagnostic.error span ~label:"missing a definition"
    ~notes:[ Help "declare a function that is defined in C with `extern`" ]
    (Format.asprintf "`%s` is declared but not defined" name)

let interface_not_satisfied name kind =
  Diagnostic.file_error
    (Format.asprintf
       "missing definition of `%s`, %a that the module's interface declares"
       name pp_kind kind)

let abstract_type_in_module span =
  Diagnostic.error span ~label:"missing a definition"
    ~notes:[ Help "define it with `type N = T;`" ]
    "abstract type outside of an interface or a module type"

let body_in_interface span =
  Diagnostic.error span ~label:"defined here"
    ~notes:[ Help "define it in the `.clm` file" ]
    "function defined in an interface"

let extern_with ~what name_of span =
  Diagnostic.error span
    ~label:(Format.asprintf "cannot have %s" what)
    ~notes:
      [
        Note "`extern` declares what is defined outside of the program";
        Help "remove `extern` if this module defines it";
      ]
    (Format.asprintf "`extern` %s with %s" name_of what)

let extern_with_body = extern_with ~what:"a body" "function"
let extern_with_initializer = extern_with ~what:"an initializer" "variable"

let module_not_found name span =
  Diagnostic.error span ~label:"module not found"
    (Format.asprintf "cannot find `%s.clmi` or `%s.clm`" name name)

let headers_failed errors span =
  Diagnostic.error span ~label:"cannot be read as C"
    ~notes:(List.map (fun error -> Diagnostic.Note error) errors)
    "failed to read C headers"

let include_cycle ids span =
  Diagnostic.error span ~label:"closes the cycle"
    ~notes:
      [ Note (ids |> List.map Module_id.name |> String.concat " includes ") ]
    "cycle detected when including a module"

let source_extension extension span =
  Diagnostic.error span
    ~label:(Format.asprintf "unexpected `%s`" extension)
    ~notes:
      [
        Help
          (Format.asprintf "include the module without its extension, `%s`"
             extension);
      ]
    "unexpected extension in the name of a module"

let several_modules span =
  Diagnostic.error span ~label:"more than one name"
    ~notes:[ Note "only C headers can be included together" ]
    "cannot include several modules at once"

let malformed_include span =
  Diagnostic.error span
    ~label:"expected the name of a module or a header as a plain string"
    "invalid argument to `#include`"

(* Paths *)

let not_declared name span =
  Diagnostic.error span ~label:"not found in this scope"
    (Format.asprintf "cannot find `%s` in this scope" name)

let not_in_module name span ~module_name =
  Diagnostic.error span
    ~label:(Format.asprintf "not found in `%s`" module_name)
    (Format.asprintf "cannot find `%s` in module `%s`" name module_name)

let unusable_macro name reason span =
  let label, what, note =
    match reason with
    | Has_parameters ->
        ( "macro with parameters",
          "with parameters",
          Diagnostic.Note
            "its parameters have no types, so it cannot be imported as a \
             function" )
    | No_usable_expression ->
        ( "not a usable expression",
          "that does not expand to a usable expression",
          Note
            "a macro of a C header is imported as the expression it expands to"
        )
  in
  Diagnostic.error span ~label ~notes:[ note ]
    (Format.asprintf "cannot use `%s`, a macro %s" name what)

let no_module name span =
  Diagnostic.error span ~label:"not found in this scope"
    (Format.asprintf "cannot find module `%s` in this scope" name)

let used_before_declared name span ~declared =
  Diagnostic.error span ~label:"used before its declaration"
    ~related:[ (declared, Format.asprintf "`%s` declared here" name) ]
    ~notes:
      [
        Note "the path in a `using` or an alias sees only what is above it";
        Help (Format.asprintf "move the declaration of `%s` above this" name);
      ]
    (Format.asprintf "`%s` is used before it is declared" name)

let no_module_in name span ~module_name =
  Diagnostic.error span
    ~label:(Format.asprintf "not found in `%s`" module_name)
    (Format.asprintf "cannot find module `%s` in module `%s`" name module_name)

let pp_tag_kind ppf : tag_kind -> unit = function
  | Tag_struct -> Format.pp_print_string ppf "struct"
  | Tag_union -> Format.pp_print_string ppf "union"
  | Tag_enum -> Format.pp_print_string ppf "enum"

(* A typedef can have the name that was meant for a tag. *)
let no_tag kind name span ~module_name ~is_name =
  let notes : Diagnostic.note list =
    if is_name then
      [
        Help
          (Format.asprintf "write the name `%s::%s` without `%a`" module_name
             name pp_tag_kind kind);
      ]
    else []
  in
  Diagnostic.error span
    ~label:(Format.asprintf "not found in `%s`" module_name)
    ~notes
    (Format.asprintf "cannot find `%a %s` in module `%s`" pp_tag_kind kind name
       module_name)

let tag_kind_differs name span ~written ~declared =
  Diagnostic.error span
    ~label:
      (Format.asprintf "expected `%a`, found `%a`" pp_tag_kind declared
         pp_tag_kind written)
    (Format.asprintf "`%s` is declared with `%a` in its header" name pp_tag_kind
       declared)

let ambiguous name span a b =
  Diagnostic.error span ~label:"ambiguous name"
    ~notes:
      [
        Note (Format.asprintf "it is in both `%s` and `%s`" a b);
        Help
          (Format.asprintf "write its path, or choose one with `using %s::%s;`"
             a name);
      ]
    (Format.asprintf "`%s` is ambiguous" name)

let tag_in_using name span ~module_name kind =
  Diagnostic.error span ~label:"not a name"
    ~notes:
      [
        Help
          (Format.asprintf "write the tag with its path: `%a %s::%s`"
             pp_tag_kind kind module_name name);
      ]
    "cannot bring a tag into scope with `using`"

(* What to say of a name that is in none of these modules. *)
let explained ~otherwise name (token : Token.t) modules =
  match
    List.find_map (fun m -> Names.find_opt name m.unusable_macros) modules
  with
  | Some reason -> unusable_macro name reason token.span
  | None -> otherwise

let entity_of (token : Token.t) = function
  | Known entity -> Ok (Some entity)
  | Unknown -> Ok None
  | Not_implemented what -> Error (Diagnostic.not_implemented token.span what)

let entry_or_missing token missing = function
  | Some entry -> entity_of token entry
  | None -> Error missing

(* What the last name of a path is, in the module the rest of it names. *)
let rec member module_ ~module_name ~last (token : Token.t) rest =
  match (Token.name token, rest) with
  | None, _ -> Ok None
  | Some name, [] -> last module_ ~module_name token name
  | Some name, next :: rest ->
      find_module name module_
      |> through name ~last next rest
           ~missing:(no_module_in name token.span ~module_name)

and through module_name ~last next rest ~missing = function
  | Some (Known module_) -> member module_ ~module_name ~last next rest
  | Some (Unknown | Not_implemented _) -> Ok None
  | None -> Error missing

(* What [using] brings in *)

(* Headers share one set of names, so what is not implemented is the same as
   anything else of C's by its name. *)
let same_entity a b =
  match (a, b) with
  | Known a, Known b -> Symbol.equal a.symbol b.symbol
  | Known { symbol; _ }, Not_implemented _
  | Not_implemented _, Known { symbol; _ } ->
      Module_id.equal (Symbol.module_ symbol) Module_id.c
  | Not_implemented _, Not_implemented _ | Unknown, _ | _, Unknown -> true

(* Every list of headers is a module with the one id. *)
let same_module a b =
  match (a, b) with
  | Known a, Known b ->
      a == b
      || (Module_id.equal a.id b.id && not (Module_id.equal a.id Module_id.c))
  | (Known _ | Unknown | Not_implemented _), _ -> true

let in_opened find ~same (token : Token.t) name used =
  let candidates =
    used.opened
    |> List.filter_map (fun { path; contents } ->
        Option.bind contents (find name)
        |> Option.map (fun entry -> (path, entry)))
  in
  match candidates with
  | [] -> None
  | (path, entry) :: rest -> (
      match List.find_opt (fun (_, other) -> not (same entry other)) rest with
      | None -> Some (Ok entry)
      | Some (other, _) -> Some (Error (ambiguous name token.span path other)))

(* A name that a `using` gives hides those of a whole module. *)
let used_entry named find ~same token name used =
  match Names.find_opt name (named used) with
  | Some { entry; _ } -> Some (Ok entry)
  | None -> in_opened find ~same token name used

let used_entity token =
  used_entry (fun used -> used.named_entities) find ~same:same_entity token

let used_module token =
  used_entry
    (fun used -> used.named_modules)
    find_module ~same:same_module token

(* A module that was not found could have had any name. *)
let missing module_ diagnostic =
  if
    List.exists
      (fun { contents; _ } -> Option.is_none contents)
      module_.used.opened
  then Ok None
  else Error diagnostic

(* What the module declares hides what its `using`s bring in. *)
let at_top ~own ~in_used module_ =
  match own module_ with
  | Some entry -> Some (Ok entry)
  | None -> in_used module_.used

let module_at_top module_ (token : Token.t) name =
  match
    at_top module_ ~own:(find_module name) ~in_used:(used_module token name)
  with
  | Some (Ok (Known m)) -> Ok (Some m)
  | Some (Ok (Unknown | Not_implemented _)) -> Ok None
  | Some (Error diagnostic) -> Error diagnostic
  | None -> missing module_ (no_module name token.span)

let entity_at_top module_ (token : Token.t) name =
  let found =
    at_top module_ ~own:(find name) ~in_used:(used_entity token name)
  in
  match (found, Prelude.find name) with
  | Some (Ok entry), _ -> entity_of token entry
  | Some (Error diagnostic), _ -> Error diagnostic
  | None, Some symbol ->
      Ok (Some { symbol; kind = Type; completeness = Complete })
  | None, None ->
      List.filter_map (fun { contents; _ } -> contents) module_.used.opened
      |> explained name token ~otherwise:(not_declared name token.span)
      |> missing module_

let from_top module_ (first : Token.t) name ~last next rest =
  match module_at_top module_ first name with
  | Ok (Some m) -> member m ~module_name:name ~last next rest
  | Ok None -> Ok None
  | Error diagnostic -> Error diagnostic

let entity module_ ~module_name (token : Token.t) name =
  find name module_
  |> entry_or_missing token
       (explained name token [ module_ ]
          ~otherwise:(not_in_module name token.span ~module_name))

(* A path is [alone] when it has one name, and ends in [last] otherwise. *)
let along segments module_ ~alone ~last =
  match segments with
  | [] -> Ok None
  | first :: rest -> (
      match (Token.name first, rest) with
      | None, _ -> Ok None
      | Some name, [] -> alone module_ first name
      | Some name, next :: rest -> from_top module_ first name ~last next rest)

let lookup path module_ =
  along (Path.segments path) module_ ~alone:entity_at_top ~last:entity

let modules_along path module_ =
  let at_top token name =
    module_at_top module_ token name |> Result.to_option |> Option.join
  in
  let inside module_ _ name =
    match find_module name module_ with
    | Some (Known m) -> Some m
    | Some (Unknown | Not_implemented _) | None -> None
  in
  let rec from find = function
    | [] | [ _ ] -> []
    | token :: rest -> (
        match Token.name token |> Option.and_then (find token) with
        | Some m -> (token, m) :: from (inside m) rest
        | None -> [])
  in
  from at_top (Path.segments path)

let tag written module_ ~module_name (token : Token.t) name =
  match Names.find_opt name module_.tags with
  | Some { kind; entry } when kind = written -> entity_of token entry
  | Some { kind = declared; _ } ->
      Error (tag_kind_differs name token.span ~written ~declared)
  | None ->
      let is_name = Option.is_some (find name module_) in
      Error (no_tag written name token.span ~module_name ~is_name)

(* The parser reports one with no module. *)
let lookup_tag node module_ =
  let segments = Ty_tag.path node |> Option.fold ~none:[] ~some:Path.segments in
  let alone _ _ _ = Ok None in
  match Ty_tag.kind node with
  | Some written -> along segments module_ ~alone ~last:(tag written)
  | None -> Ok None

(* The paths of [using]s and aliases *)

let nested_module module_ ~module_name (token : Token.t) name =
  match find_module name module_ with
  | Some (Known m) -> Ok (Some m)
  | Some (Unknown | Not_implemented _) -> Ok None
  | None -> Error (no_module_in name token.span ~module_name)

let is_module_name name module_ =
  Names.mem name module_.modules || Names.mem name module_.used.named_modules

(* A name that the file gives to a module only further down. One of a module
   opened whole does not count, as the name would then mean something else in
   the rest of the file. *)
let declared_below ~module_names segments module_ =
  match segments with
  | [] -> None
  | (first : Token.t) :: _ -> (
      let below name =
        Names.find_opt name module_names
        |> Option.map (fun declared -> (name, declared))
      in
      match Token.name first |> Option.and_then below with
      | Some (name, (declared : Source.Span.t))
        when declared.start > first.span.start
             && not (is_module_name name module_) ->
          Some (used_before_declared name first.span ~declared)
      | Some _ | None -> None)

(* The module a path stands for, with what has been read of the file so far. *)
let module_of_path ~module_names segments module_ =
  match declared_below ~module_names segments module_ with
  | Some diagnostic -> Error diagnostic
  | None -> along segments module_ ~alone:module_at_top ~last:nested_module

(* [using] *)

let pp_segments ppf segments =
  let pp_separator ppf () = Format.pp_print_string ppf "::" in
  let pp_segment ppf (token : Token.t) = Token.pp_spelling ppf token.kind in
  Format.pp_print_list ~pp_sep:pp_separator pp_segment ppf segments

let add_named ~same ~taken name { entry; span } names =
  let twice earlier = Error (declared_twice name span ~earlier) in
  match (Names.find_opt name names, taken name, entry) with
  | Some earlier, _, _ when same earlier.entry entry -> Ok names
  | Some earlier, _, _ -> twice earlier.span
  | None, Some (Declared_at earlier), (Known _ | Not_implemented _) ->
      twice earlier
  | None, Some In_interface, (Known _ | Not_implemented _) ->
      Error (supplied_by_interface name span)
  | None, Some _, Unknown -> Ok names
  | None, None, _ -> Ok (Names.add name { entry; span } names)

(* What a name is in the module a `using` takes it from: an entity, a module or
   both. *)
let brought source ~module_name (token : Token.t) name =
  let unknown = (Some Unknown, Some Unknown) in
  match source with
  | None -> (unknown, [])
  | Some m -> (
      match (find name m, find_module name m, Names.find_opt name m.tags) with
      | None, None, Some { kind; _ } ->
          (unknown, [ tag_in_using name token.span ~module_name kind ])
      | None, None, None ->
          ( unknown,
            [
              explained name token [ m ]
                ~otherwise:(not_in_module name token.span ~module_name);
            ] )
      | entity, module_, _ -> ((entity, module_), []))

let use_name ~taken source ~module_name (used, diagnostics) (token : Token.t) =
  match Token.name token with
  | None -> (used, diagnostics)
  | Some name ->
      let (entity, module_), missing = brought source ~module_name token name in
      let add ~same ~taken entry names =
        match entry with
        | None -> (names, [])
        | Some entry -> (
            match
              add_named ~same ~taken name { entry; span = token.span } names
            with
            | Ok names -> (names, [])
            | Error diagnostic -> (names, [ diagnostic ]))
      in
      let named_entities, entity_clash =
        add ~same:same_entity ~taken:taken.entity entity used.named_entities
      in
      let named_modules, module_clash =
        add ~same:same_module ~taken:taken.module_ module_ used.named_modules
      in
      ( { used with named_entities; named_modules },
        diagnostics @ missing @ entity_clash @ module_clash )

let rec all_but_last = function
  | [] | [ _ ] -> []
  | first :: rest -> first :: all_but_last rest

let using ~taken ~module_names decl module_ =
  let used = module_.used in
  let source segments =
    match module_of_path ~module_names segments module_ with
    | Ok source -> (source, [])
    | Error diagnostic -> (None, [ diagnostic ])
  in
  let names segments tokens =
    let module_name = Format.asprintf "%a" pp_segments segments in
    let source, diagnostics = source segments in
    tokens
    |> List.fold ~init:(used, diagnostics) (use_name ~taken source ~module_name)
  in
  match Using_decl.form decl with
  | None -> (used, [])
  | Some (Using_module path) ->
      let segments = Path.segments path in
      let contents, diagnostics = source segments in
      let path = Format.asprintf "%a" pp_segments segments in
      ({ used with opened = used.opened @ [ { path; contents } ] }, diagnostics)
  | Some (Using_names { path; names = tokens }) ->
      names (Path.segments path) tokens
  | Some (Using_name path) -> (
      let segments = Path.segments path in
      match (all_but_last segments, List.rev segments) with
      | [], _ | _, [] -> (used, [])
      | (_ :: _ as segments), last :: _ -> names segments [ last ])

(* Functions, variables and types *)

let add_entity name entry st =
  let module_ = st.module_ in
  {
    st with
    module_ = { module_ with entities = Names.add name entry module_.entities };
  }

let completeness_of = function
  | Declares -> Needs_definition
  | Defines | Declares_extern -> Complete

let add_new name { role; kind; _ } st =
  let module_ = st.module_ in
  let symbol = Symbol.make module_.id ~index:module_.next_index name in
  { st with module_ = { module_ with next_index = module_.next_index + 1 } }
  |> add_entity name
       (Known { symbol; kind; completeness = completeness_of role })

(* The symbol stays the entity's, so that the module and those that include it
   agree on what the name is. *)
let complete name (entity : entity) =
  add_entity name (Known { entity with completeness = Complete })

(* A function or a variable is complete in an interface only if it is
   `extern`. *)
let not_the_interface's name span = function
  | Function | Variable -> extern_only_in_interface name span
  | Type | Constant -> supplied_by_interface name span

(* The first declaration in the file of a name that the interface has. *)
let implement name { role; kind; span } (entity : entity) st =
  if entity.kind <> kind then
    st
    |> report (kind_differs name span ~interface_kind:entity.kind)
    |> complete name entity
  else
    match (entity.completeness, role) with
    | Complete, (Declares | Defines) ->
        report (not_the_interface's name span kind) st
    | Needs_definition, Declares_extern ->
        st |> report (extern_not_in_interface name span) |> complete name entity
    | Needs_definition, Defines -> complete name entity st
    | Needs_definition, Declares | Complete, Declares_extern -> st

let clashes earlier declared =
  earlier.kind <> declared.kind
  ||
  match declared.kind with
  | Variable | Type | Constant -> true
  | Function -> (
      match (earlier.role, declared.role) with
      | Defines, (Defines | Declares_extern)
      | Declares, Declares_extern
      | Declares_extern, (Declares | Defines) ->
          true
      | Declares, (Declares | Defines) | Defines, Declares -> false
      | Declares_extern, Declares_extern -> false)

let record name declared st =
  { st with declared = Names.add name declared st.declared }

(* A definition stays the one on record, so that a second one clashes with it. *)
let declare_again name ~earlier declared entity st =
  match (earlier.role, declared.role) with
  | Defines, _ -> st
  | (Declares | Declares_extern), Defines ->
      st |> complete name entity |> record name declared
  | (Declares | Declares_extern), (Declares | Declares_extern) ->
      record name declared st

let declare name declared st =
  match (Names.find_opt name st.declared, find name st.module_) with
  | Some earlier, _ when clashes earlier declared ->
      report (declared_twice name declared.span ~earlier:earlier.span) st
  | _, Some (Unknown | Not_implemented _) -> st
  | None, Some (Known entity) ->
      st |> implement name declared entity |> record name declared
  | Some earlier, Some (Known entity) ->
      declare_again name ~earlier declared entity st
  | _, None -> st |> add_new name declared |> record name declared

(* A name as it is declared. [None] when it is missing or malformed, which the
   parser or the lexer has reported. *)
let declared_name (token : Token.t option) =
  match token with
  | None -> None
  | Some token ->
      Token.name token |> Option.map (fun name -> (name, token.span))

let declare_token token ~kind ~role st =
  match declared_name token with
  | Some (name, span) -> declare name { role; kind; span } st
  | None -> st

(* As in C, the enumerators of a type are declared where the type is written. *)
let enumerators ty st =
  ty
  |> Option.fold ~none:[] ~some:Type.enumerators
  |> List.fold ~init:st (fun st enumerator ->
      declare_token (Enumerator.name enumerator) ~kind:Constant ~role:Defines st)

let specifiers tokens st =
  tokens
  |> List.fold ~init:st (fun st (token : Token.t) ->
      match token.kind with
      | Extern -> st
      | kind ->
          not_implemented token.span
            (Format.asprintf "`%a` at module level is" Token.pp_kind kind)
            st)

(* A body that cannot be there is reported, and the function is then taken to be
   declared there. *)
let function_role decl file_kind ~extern =
  match (extern, Fn_decl.body decl, file_kind) with
  | true, _, _ -> Declares_extern
  | false, Some _, Implementation -> Defines
  | false, None, _ | false, Some _, Interface -> Declares

let misplaced_body decl ~extern st =
  match (Option.bind (Fn_decl.body decl) span, extern, st.file_kind) with
  | Some span, true, _ -> report (extern_with_body span) st
  | Some span, false, Interface -> report (body_in_interface span) st
  | Some _, false, Implementation | None, _, _ -> st

let extern_initializer variable st =
  match Option.bind (Variable.initializer_ variable) expr_span with
  | Some span -> report (extern_with_initializer span) st
  | None -> st

let add_unknown token st =
  match declared_name token with
  | Some (name, _) -> add_entity name Unknown st
  | None -> st

let function_ decl st =
  let name = Fn_decl.name decl in
  match Fn_decl.type_params decl with
  | param :: _ ->
      st
      |> not_implemented_node param "generic functions are"
      |> add_unknown name
  | [] ->
      let extern = Fn_decl.is_extern decl in
      let role = function_role decl st.file_kind ~extern in
      st
      |> specifiers (Fn_decl.specifiers decl)
      |> misplaced_body decl ~extern
      |> declare_token name ~kind:Function ~role

let variable_role st ~extern =
  match (extern, st.file_kind) with
  | true, _ -> Declares_extern
  | false, Interface -> Declares
  | false, Implementation -> Defines

let variables decl st =
  let extern = Var_decl.is_extern decl in
  let role = variable_role st ~extern in
  let st =
    st
    |> specifiers (Var_decl.specifiers decl)
    |> enumerators (Var_decl.ty decl)
  in
  Var_decl.variables decl
  |> List.fold ~init:st (fun st variable ->
      st
      |> (if extern then extern_initializer variable else Fun.id)
      |> declare_token (Variable.name variable) ~kind:Variable ~role)

let abstract_type decl name st =
  match (st.file_kind, span decl) with
  | Interface, _ -> declare_token name ~kind:Type ~role:Declares st
  | Implementation, Some span ->
      st |> report (abstract_type_in_module span) |> add_unknown name
  | Implementation, None -> add_unknown name st

let type_ decl st =
  let name = Type_def.name decl in
  match (Type_def.type_params decl, Type_def.ty decl) with
  | param :: _, _ ->
      st |> not_implemented_node param "generic types are" |> add_unknown name
  | [], None -> abstract_type decl name st
  | [], (Some _ as ty) ->
      st |> declare_token name ~kind:Type ~role:Defines |> enumerators ty

(* Modules *)

let add_module token entry st =
  match declared_name token with
  | None -> st
  | Some (name, span) -> (
      let bound = find_module name st.module_ in
      let used = Names.find_opt name st.module_.used.named_modules in
      match (Names.find_opt name st.declared_modules, bound, used) with
      | Some earlier, _, _
      | None, None, Some { entry = Known _ | Not_implemented _; span = earlier }
        ->
          report (declared_twice name span ~earlier) st
      | None, Some _, _ -> report (supplied_by_interface name span) st
      | None, None, (Some { entry = Unknown; _ } | None) ->
          let module_ = st.module_ in
          let modules = Names.add name entry module_.modules in
          {
            st with
            module_ = { module_ with modules };
            declared_modules = Names.add name span st.declared_modules;
          })

let included_file include_ file name span =
  match include_ file with
  | Included m -> Ok m
  | Not_found -> Error (module_not_found name span)
  | Cycle ids -> Error (include_cycle ids span)
  | Headers_failed errors -> Error (headers_failed errors span)

(* The module an [#include] denotes, or what is wrong with it. *)
let included include_ macro span =
  match Include.of_macro macro with
  | Module name -> included_file include_ (Module name) name span
  | C_headers names ->
      included_file include_ (Headers names) (String.concat ", " names) span
  | System_module -> Error (Diagnostic.not_implemented span "include paths are")
  | Source_extension extension -> Error (source_extension extension span)
  | Several_modules -> Error (several_modules span)
  | Malformed -> Error (malformed_include span)

let bind_include include_ macro name st =
  match span macro with
  | None -> add_module name Unknown st
  | Some span -> (
      match included include_ macro span with
      | Ok m -> add_module name (Known m) st
      | Error diagnostic -> st |> report diagnostic |> add_module name Unknown)

let included_module = function
  | Decl_module decl -> (
      match Module_decl.form decl with
      | Some (Module_bound (Me_macro macro)) when Include.is_include macro -> (
          match Include.of_macro macro with
          | Module name -> Some name
          | C_headers _ | System_module | Source_extension _ | Several_modules
          | Malformed ->
              None)
      | Some
          ( Module_bound _ | Module_with_body _ | Functor_with_body _
          | Functor_declared _ )
      | None ->
          None)
  | Decl_type _ | Decl_var _ | Decl_fn _ | Decl_static_assert _ | Decl_macro _
  | Decl_attr _ | Decl_module_type _ | Decl_using _ | Decl_error _ ->
      None

let alias name path st =
  let segments =
    Me_path.path path |> Option.fold ~none:[] ~some:Path.segments
  in
  match module_of_path ~module_names:st.module_names segments st.module_ with
  | Ok (Some m) -> add_module name (Known m) st
  | Ok None -> add_module name Unknown st
  | Error diagnostic -> st |> report diagnostic |> add_module name Unknown

let module_not_implemented decl what st =
  st
  |> not_implemented_node decl what
  |> add_module (Module_decl.name decl) Unknown

let module_expr include_ decl expr st =
  match expr with
  | Me_macro macro when Include.is_include macro ->
      bind_include include_ macro (Module_decl.name decl) st
  | Me_macro _ -> module_not_implemented decl "this macro as a module is" st
  | Me_path path -> alias (Module_decl.name decl) path st
  | Me_apply _ -> module_not_implemented decl "functor applications are" st
  | Me_switch _ -> module_not_implemented decl "module switches are" st
  | Me_error _ -> add_module (Module_decl.name decl) Unknown st

let module_ include_ decl st =
  match (Module_decl.ascription decl, Module_decl.form decl) with
  | _, Some (Module_with_body _) ->
      module_not_implemented decl "nested modules are" st
  | _, Some (Functor_with_body _ | Functor_declared _) ->
      module_not_implemented decl "functors are" st
  | Some _, Some (Module_bound _) ->
      module_not_implemented decl "module types are" st
  | None, Some (Module_bound expr) -> module_expr include_ decl expr st
  | _, None -> add_module (Module_decl.name decl) Unknown st

let declaration st = function
  | Decl_fn decl -> function_ decl st
  | Decl_var decl -> variables decl st
  | Decl_type decl -> type_ decl st
  | Decl_module_type decl -> not_implemented_node decl "module types are" st
  | Decl_static_assert decl -> not_implemented_node decl "`static_assert` is" st
  | Decl_macro decl ->
      not_implemented_node decl "macros that expand to declarations are" st
  | Decl_module _ | Decl_using _ | Decl_attr _ | Decl_error _ -> st

let taken_by_file st =
  let earlier name declared_at bound =
    match (declared_at, bound name st.module_) with
    | Some span, _ -> Some (Declared_at span)
    | None, Some (Known _ | Not_implemented _) -> Some In_interface
    | None, (Some Unknown | None) -> None
  in
  {
    entity =
      (fun name ->
        let declared_at =
          Names.find_opt name st.declared
          |> Option.map (fun (declared : declared) -> declared.span)
        in
        earlier name declared_at find);
    module_ =
      (fun name ->
        earlier name (Names.find_opt name st.declared_modules) find_module);
  }

let use decl st =
  let used, diagnostics =
    using ~taken:(taken_by_file st) ~module_names:st.module_names decl
      st.module_
  in
  { st with module_ = { st.module_ with used } }
  |> List.fold_right report diagnostics

(* Modules and [using]s are read in order, each with those above it. The rest of
   the file has been read by then, as a [using] can clash with any of it. *)
let module_or_using include_ st = function
  | Decl_module decl -> module_ include_ decl st
  | Decl_using decl -> use decl st
  | Decl_fn _ | Decl_var _ | Decl_type _ | Decl_module_type _
  | Decl_static_assert _ | Decl_macro _ | Decl_attr _ | Decl_error _ ->
      st

let names_for_modules = function
  | Decl_module decl -> Option.to_list (Module_decl.name decl)
  | Decl_using decl -> (
      match Using_decl.form decl with
      | Some (Using_name path) -> (
          match List.rev (Path.segments path) with
          | last :: _ -> [ last ]
          | [] -> [])
      | Some (Using_names { names; _ }) -> names
      | Some (Using_module _) | None -> [])
  | Decl_fn _ | Decl_var _ | Decl_type _ | Decl_module_type _
  | Decl_static_assert _ | Decl_macro _ | Decl_attr _ | Decl_error _ ->
      []

let first_module_names decls =
  decls
  |> List.concat_map names_for_modules
  |> List.fold ~init:Names.empty (fun names (token : Token.t) ->
      match Token.name token with
      | Some name when not (Names.mem name names) ->
          Names.add name token.span names
      | Some _ | None -> names)

(* C headers *)

(* A file *)

let empty id =
  {
    id;
    header_files = [];
    entities = Names.empty;
    modules = Names.empty;
    tags = Names.empty;
    unusable_macros = Names.empty;
    used = nothing_used;
    next_index = 0;
  }

let of_headers ~files ~tags ~unusable_macros entries =
  {
    (empty Module_id.c) with
    header_files = files;
    entities = Names.of_seq (List.to_seq entries);
    tags = Names.of_seq (List.to_seq tags);
    unusable_macros = Names.of_seq (List.to_seq unusable_macros);
  }

(* A function declared without a body is completed by its definition in
   whichever order the two come. *)
let definitions_owed st =
  Names.fold
    (fun name (entry : entity entry) st ->
      match entry with
      | Known { kind; completeness = Needs_definition; _ } -> (
          match Names.find_opt name st.declared with
          | None -> report (interface_not_satisfied name kind) st
          | Some { span; _ } -> report (never_defined name span) st)
      | Known { completeness = Complete; _ } | Unknown | Not_implemented _ -> st)
    st.module_.entities st

let read id file_kind ~interface ~include_ file =
  let module_ = Option.value interface ~default:(empty id) in
  let decls = File.decls file in
  {
    module_ = { module_ with used = nothing_used };
    file_kind;
    declared = Names.empty;
    declared_modules = Names.empty;
    module_names = first_module_names decls;
    diagnostics = [];
  }
  |> fun st ->
  let st = List.fold ~init:st declaration decls in
  List.fold ~init:st (module_or_using include_) decls

let result st = (st.module_, List.rev st.diagnostics)

let of_interface id ~include_ file =
  read id Interface ~interface:None ~include_ file |> result

let of_implementation id ~interface ~include_ file =
  read id Implementation ~interface ~include_ file |> definitions_owed |> result
