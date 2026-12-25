include Modules_intf.Types
open Ast
module Diagnostic = Source.Diagnostic
module Module_id = Symbol.Module_id
module Names = String.Map

type t = {
  id : Module_id.t;
  entities : entity entry Names.t;
  modules : t entry Names.t;
  tags : tag Names.t;
  next_index : int;
}

let id m = m.id
let find name m = Names.find_opt name m.entities
let find_module name m = Names.find_opt name m.modules
let next_index m = m.next_index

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
  Diagnostic.error span ~label:"declared again here"
    ~related:[ (earlier, "first declared here") ]
    (Format.asprintf "`%s` is declared twice" name)

let supplied_by_interface name span =
  Diagnostic.error span ~label:"defined again here"
    (Format.asprintf
       "`%s` is defined by the module's interface and must not be defined again"
       name)

let extern_not_in_interface name span =
  Diagnostic.error span ~label:"not `extern` in the interface"
    ~notes:[ "modules that see only the interface need to know it is C's" ]
    (Format.asprintf
       "`%s` must be declared `extern` in the module's interface too" name)

let kind_differs name span ~interface_kind =
  Diagnostic.error span
    ~label:(Format.asprintf "not %a" pp_kind interface_kind)
    (Format.asprintf "`%s` must be %a, as the module's interface declares it"
       name pp_kind interface_kind)

let never_defined name span =
  Diagnostic.error span ~label:"has no definition"
    ~notes:[ "a function defined in C is declared with `extern`" ]
    (Format.asprintf "`%s` is declared but not defined" name)

let interface_not_satisfied name kind =
  Diagnostic.file_error
    (Format.asprintf
       "the module must define `%s`, %a that its interface declares" name
       pp_kind kind)

let abstract_type_in_module span =
  Diagnostic.error span ~label:"has no definition"
    ~notes:[ "a type is defined with `type N = T;`" ]
    "an abstract type must be declared in an interface or a module type"

let body_in_interface span =
  Diagnostic.error span ~label:"defined here"
    ~notes:[ "define it in the `.c6` file" ]
    "an interface must not define a function"

let module_not_found name span =
  Diagnostic.error span ~label:"not found"
    (Format.asprintf "there is no `%s.c6i` or `%s.c6`" name name)

let headers_failed errors span =
  Diagnostic.error span ~label:"cannot be read as C" ~notes:errors
    "a header must be found, and must have no errors"

let include_cycle ids span =
  Diagnostic.error span ~label:"closes the cycle"
    ~notes:[ ids |> List.map Module_id.name |> String.concat " includes " ]
    "includes must not form a cycle"

let source_extension extension span =
  Diagnostic.error span ~label:"has an extension"
    (Format.asprintf "a module must be included without its extension, `%s`"
       extension)

let several_modules span =
  Diagnostic.error span ~label:"more than one name"
    "only C headers can be included together"

let malformed_include span =
  Diagnostic.error span ~label:"not a plain string"
    "`#include` must be given the name of a module or a header as a string"

(* Paths *)

let not_declared name span =
  Diagnostic.error span ~label:"not declared"
    (Format.asprintf "nothing named `%s` is in scope" name)

let not_in_module name span ~module_name =
  Diagnostic.error span ~label:"not found"
    (Format.asprintf "module `%s` has nothing named `%s`" module_name name)

let no_module name span =
  Diagnostic.error span ~label:"not a module"
    (Format.asprintf "no module named `%s` is in scope" name)

let no_module_in name span ~module_name =
  Diagnostic.error span ~label:"not found"
    (Format.asprintf "module `%s` has no module `%s`" module_name name)

let pp_tag_kind ppf : tag_kind -> unit = function
  | Tag_struct -> Format.pp_print_string ppf "struct"
  | Tag_union -> Format.pp_print_string ppf "union"
  | Tag_enum -> Format.pp_print_string ppf "enum"

(* A typedef can have the name that was meant for a tag. *)
let no_tag kind name span ~module_name ~is_name =
  let notes =
    if is_name then
      [
        Format.asprintf "`%s::%s` is a name of its own, written without `%a`"
          module_name name pp_tag_kind kind;
      ]
    else []
  in
  Diagnostic.error span ~label:"not found" ~notes
    (Format.asprintf "module `%s` has no `%a %s`" module_name pp_tag_kind kind
       name)

let tag_kind_differs name span ~written ~declared =
  Diagnostic.error span
    ~label:(Format.asprintf "written with `%a`" pp_tag_kind written)
    (Format.asprintf "`%s` must be written with `%a`, as its header declares it"
       name pp_tag_kind declared)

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

let from_top module_ (first : Token.t) name ~last next rest =
  find_module name module_
  |> through name ~last next rest ~missing:(no_module name first.span)

let entity module_ ~module_name (token : Token.t) name =
  find name module_
  |> entry_or_missing token (not_in_module name token.span ~module_name)

let lookup path module_ =
  match Path.segments path with
  | [] -> Ok None
  | first :: rest -> (
      match (Token.name first, rest) with
      | None, _ -> Ok None
      | Some name, [] -> (
          match (find name module_, Prelude.find name) with
          | None, Some symbol ->
              Ok (Some { symbol; kind = Type; completeness = Complete })
          | entry, _ ->
              entry_or_missing first (not_declared name first.span) entry)
      | Some name, next :: rest ->
          from_top module_ first name ~last:entity next rest)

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
  match (Ty_tag.kind node, segments) with
  | Some written, first :: next :: rest -> (
      match Token.name first with
      | None -> Ok None
      | Some name -> from_top module_ first name ~last:(tag written) next rest)
  | _, ([] | [ _ ]) | None, _ -> Ok None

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

(* The interface's symbol stays the entity's, so that the module and those that
   include it agree on what the name is. *)
let complete name { role; kind; span } (entity : entity) st =
  if entity.kind <> kind then
    st
    |> report (kind_differs name span ~interface_kind:entity.kind)
    |> add_entity name (Known { entity with completeness = Complete })
  else
    match (entity.completeness, role) with
    | Complete, Defines -> report (supplied_by_interface name span) st
    | Needs_definition, Declares_extern ->
        st
        |> report (extern_not_in_interface name span)
        |> add_entity name (Known { entity with completeness = Complete })
    | Needs_definition, Defines ->
        add_entity name (Known { entity with completeness = Complete }) st
    | _, Declares | Complete, Declares_extern -> st

let clashes earlier declared =
  earlier.kind <> declared.kind
  ||
  match (earlier.role, declared.role) with
  | _ when declared.kind = Type -> true
  | Defines, (Defines | Declares_extern)
  | Declares, Declares_extern
  | Declares_extern, (Declares | Defines) ->
      true
  | Declares, (Declares | Defines) | Defines, Declares -> false
  | Declares_extern, Declares_extern -> false

let record name declared st =
  { st with declared = Names.add name declared st.declared }

let declare name declared st =
  match (Names.find_opt name st.declared, find name st.module_) with
  | Some earlier, _ when clashes earlier declared ->
      report (declared_twice name declared.span ~earlier:earlier.span) st
  | _, Some (Unknown | Not_implemented _) -> st
  | _, Some (Known entity) ->
      st |> complete name declared entity |> record name declared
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

let is_extern (token : Token.t) =
  match token.kind with Extern -> true | _ -> false

let specifiers tokens st =
  tokens
  |> List.filter (fun token -> not (is_extern token))
  |> List.fold ~init:st (fun st (token : Token.t) ->
      not_implemented token.span
        (Format.asprintf "`%a` at module level is" Token.pp_kind token.kind)
        st)

(* A body in an interface is reported, and the function is then taken to be
   declared there. *)
let function_role decl file_kind ~extern =
  match (Fn_decl.body decl, file_kind, extern) with
  | Some _, Implementation, _ -> Defines
  | _, _, true -> Declares_extern
  | None, _, false | Some _, Interface, false -> Declares

let interface_body decl st =
  match (st.file_kind, Option.bind (Fn_decl.body decl) span) with
  | Interface, Some span -> report (body_in_interface span) st
  | Interface, None | Implementation, _ -> st

let add_unknown token st =
  match declared_name token with
  | Some (name, _) -> add_entity name Unknown st
  | None -> st

let function_ decl st =
  let written = Fn_decl.specifiers decl in
  let name = Fn_decl.name decl in
  match Fn_decl.type_params decl with
  | param :: _ ->
      st
      |> not_implemented_node param "generic functions are"
      |> add_unknown name
  | [] ->
      let extern = List.exists is_extern written in
      let role = function_role decl st.file_kind ~extern in
      st |> specifiers written |> interface_body decl
      |> declare_token name ~kind:Function ~role

let variable_role st ~extern =
  match (extern, st.file_kind) with
  | true, _ -> Declares_extern
  | false, Interface -> Declares
  | false, Implementation -> Defines

let variables decl st =
  let written = Var_decl.specifiers decl in
  let role = variable_role st ~extern:(List.exists is_extern written) in
  let st = st |> specifiers written |> enumerators (Var_decl.ty decl) in
  Var_decl.variables decl
  |> List.fold ~init:st (fun st variable ->
      declare_token (Variable.name variable) ~kind:Variable ~role st)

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
      match (Names.find_opt name st.declared_modules, bound) with
      | Some earlier, _ -> report (declared_twice name span ~earlier) st
      | None, Some _ -> report (supplied_by_interface name span) st
      | None, None ->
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
  | System_module _ ->
      Error (Diagnostic.not_implemented span "include paths are")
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

let module_not_implemented decl what st =
  st
  |> not_implemented_node decl what
  |> add_module (Module_decl.name decl) Unknown

let module_expr include_ decl expr st =
  match expr with
  | Me_macro macro when Include.is_include macro ->
      bind_include include_ macro (Module_decl.name decl) st
  | Me_macro _ -> module_not_implemented decl "this macro as a module is" st
  | Me_path _ -> module_not_implemented decl "module aliases are" st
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

let declaration include_ st = function
  | Decl_fn decl -> function_ decl st
  | Decl_var decl -> variables decl st
  | Decl_module decl -> module_ include_ decl st
  | Decl_type decl -> type_ decl st
  | Decl_module_type decl -> not_implemented_node decl "module types are" st
  | Decl_static_assert decl -> not_implemented_node decl "`static_assert` is" st
  | Decl_macro decl ->
      not_implemented_node decl "macros that expand to declarations are" st
  | Decl_attr _ | Decl_error _ -> st

(* C headers *)

(* A file *)

let empty id =
  {
    id;
    entities = Names.empty;
    modules = Names.empty;
    tags = Names.empty;
    next_index = 0;
  }

let of_headers ~tags entries =
  {
    (empty Module_id.c) with
    entities = Names.of_seq (List.to_seq entries);
    tags = Names.of_seq (List.to_seq tags);
  }

let owes_definition name st =
  match find name st.module_ with
  | Some (Known { completeness = Needs_definition; _ }) -> true
  | Some (Known { completeness = Complete; _ } | Unknown | Not_implemented _)
  | None ->
      false

(* A function declared without a body is completed by its definition in
   whichever order the two come. *)
let definitions_owed st =
  Names.fold
    (fun name (entry : entity entry) st ->
      match (entry, Names.find_opt name st.declared) with
      | Known { kind; _ }, None when owes_definition name st ->
          report (interface_not_satisfied name kind) st
      | Known _, Some { span; _ } when owes_definition name st ->
          report (never_defined name span) st
      | (Known _ | Unknown | Not_implemented _), _ -> st)
    st.module_.entities st

let read id file_kind ~interface ~include_ file =
  {
    module_ = Option.value interface ~default:(empty id);
    file_kind;
    declared = Names.empty;
    declared_modules = Names.empty;
    diagnostics = [];
  }
  |> fun st -> File.decls file |> List.fold ~init:st (declaration include_)

let result st = (st.module_, List.rev st.diagnostics)

let of_interface id ~include_ file =
  read id Interface ~interface:None ~include_ file |> result

let of_implementation id ~interface ~include_ file =
  read id Implementation ~interface ~include_ file |> definitions_owed |> result
