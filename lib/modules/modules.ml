include Module_contents

include (
  Path_lookup :
    Path_lookup_intf.Public
      with type t := t
       and type module_ := module_
       and type loaded := Loaded.t
       and type 'found looked_up = 'found Path_lookup.looked_up)

open Ast
open Errors
open Path_lookup
module Module_id = Symbol.Module_id
module Instance_id = Symbol.Instance_id
module Body_id = Symbol.Body_id

let abstract_type_in_module = Errors.abstract_type_in_module
let constant_without_value = Errors.constant_without_value
let hides_deprecated = Errors.hides_deprecated
let defined_as_itself = Errors.defined_as_itself

module Applied_in_own_body = Applied_in_own_body
module Functor_steps = Functor_steps
module Storage_classes = Storage_classes

let as_argument = Argument.of_module
let arguments_of_parameters = Argument.of_parameters

type found_module =
  | File_module of { module_id : Module_id.t; loaded : Loaded.t }
  | C_module of { files : Symbol.Header_id.t list; loaded : Loaded.t }

type noted_name =
  | Declares of { span : Source.Span.t; entity : entity }
  | Declares_module of {
      span : Source.Span.t;
      name : string;
      module_ : module_;
      owner : Symbol.Owner.t;
      naming : naming;
      bound_in : t;
    }
  | Declares_module_type of {
      span : Source.Span.t;
      name : string;
      declares : t;
      owner : Symbol.Owner.t;
      naming : naming;
      bound_in : t;
    }
  | Refines of { span : Source.Span.t; symbol : Symbol.t }
  | Module_path of module_ looked_up
  | Module_type_path of t looked_up
  | Brings_in of brought_in

and brought_in = Using_names.name_named =
  | Entity_named of entity looked_up
  | Module_named of module_ looked_up
  | Module_type_named of t looked_up

and naming = Made_here | Alias | Defines_declared

type read = {
  module_ : t;
  noted_names : noted_name list;
  diagnostics : Diagnostic.t list;
}

(** What the declarations are written in. *)
type container = Interface | Implementation | Module_type

(* What a declaration does for its name. *)
type role =
  | Declares  (** `int f();`, or `type T;` and `int x;` in an interface *)
  | Defines  (** [int f() { return 1; }], `type T = int;` *)
  | Declares_extern  (** `extern int f();`: the definition is a C symbol's *)

type declared = {
  role : role;
  kind : entity_kind;
  span : Source.Span.t;
  deprecated : Attributes.mark option;
}

type awaited = {
  declared_as : module_ entry;
  aliases : module_ place entry Names.t;
      (** of the module or of one inside it, as `module again = s;` in the
          interface *)
}
(** A module that the interface only declares, until the file defines it. *)

type definition = { name : string; span : Source.Span.t; awaited : awaited }

type comparison = {
  module_type : t;
  implementation : t;
  at : Source.Span.t;  (** where the implementation is named *)
  asked_by : asked_by;
  defines : definition option;  (** `None` for `module m : S = a;` *)
  before : argument list;
      (** for an argument of a functor, those before it, which its module type
          can name *)
  around : around option;  (** and what is around the functor *)
}
(** That [implementation] has what [module_type] asks for, as far as the file
    could tell when it came to it. A definition below can show that it has not.
*)

type wrong = { comparison : comparison; diagnostics : Diagnostic.t list }
(** What is reported of a definition that is wrong. That is nothing if it only
    depends on another one. *)

type wrong_definition =
  | Found_once of wrong
      (** by the last reading, which can have found others that it is wrong
          because of *)
  | Found_again of wrong
      (** by this reading, as the same module. It is taken for wrong until the
          end of the reading. *)
  | Confirmed of Diagnostic.t list  (** in every reading from now on *)

type wrong_definitions = wrong_definition Names.t
(** The modules that the interface declares and that this file does not define
    rightly. *)

type state = {
  module_ : t;
  loaded : Loaded.t;  (** the files that were read for what is above *)
  container : container;
  origin : Body_id.origin;  (** of the file *)
  declared : declared Names.t;  (** by this file, so far *)
  declared_modules : Source.Span.t Names.t;
  declared_module_types : Source.Span.t Names.t;
  interface_modules : module_ place entry Names.t;
  awaited_modules : awaited Names.t;
      (** those that the interface declares by their module type, and that this
          file has not defined so far. No path finds them. *)
  definitions : Name_matching.definitions;
  comparisons : comparison list;  (** the last one first *)
  wrong_definitions : wrong_definitions;
      (** that earlier readings of the file have found *)
  owner : Symbol.Owner.t;  (** of what is declared *)
  first_named : First_named.t;
  outer : state option;
      (** what has been read of the file or the body around this, up to the body
          in braces or the parameters that this is *)
  noted_names : noted_name list;  (** in this file, so far *)
  diagnostics : Diagnostic.t list;  (** the last one first *)
}
(** What has been read so far. Each function below that takes a declaration
    takes the state before it and gives the one after. *)

let report diagnostic st =
  { st with diagnostics = diagnostic :: st.diagnostics }

let note noted st = { st with noted_names = noted :: st.noted_names }

(* Notes a path that was looked up, as [make_entry] makes it, if a name in it
   was found. *)
let note_path make_entry (looked_up : _ looked_up) st =
  match looked_up with
  | { found = Ok None | Error _; modules = []; _ } -> st
  | { found = Ok (Some _); _ }
  | { found = Ok None | Error _; modules = _ :: _; _ } ->
      note (make_entry looked_up) st

(* The functor whose body this is in. *)
let functor_around { owner; _ } =
  match owner with
  | Functor { functor_; _ } -> Some functor_
  | In_file _ | Module _ | Module_type | Parameter _ | Application _ -> None

let not_implemented span what = report (Diagnostic.not_implemented span what)

let not_implemented_node node what st =
  match span node with Some span -> not_implemented span what st | None -> st

(* Functions, variables and types *)

let add_entity name entry st =
  let module_ = st.module_ in
  {
    st with
    module_ = { module_ with entities = Names.add name entry module_.entities };
  }

let completeness_of = function
  | Declares -> Needs_definition
  | Defines -> Defined
  | Declares_extern -> Extern

let new_symbol name st =
  Symbol.make ~owner:st.owner st.module_.id ~index:st.module_.next_index name

let new_entity symbol ({ role; kind; deprecated; span = _ } : declared) =
  {
    symbol;
    kind;
    completeness = completeness_of role;
    sameness = Same_symbol;
    deprecated;
  }

let add_new name entity st =
  let module_ = st.module_ in
  { st with module_ = { module_ with next_index = module_.next_index + 1 } }
  |> add_entity name (Known entity)

(* The symbol stays the entity's, so that the module and those that include it
   agree on what the name is. *)
let complete name (entity : entity) =
  add_entity name (Known { entity with completeness = Defined })

(* What the names are from that are there before anything is read. *)
let declared_by st : declared_by =
  match st.owner with
  | Functor { path = []; _ } -> Module_type_of_functor
  | Functor { path = _ :: _; _ } | In_file (_ :: _) -> Module_type_of_module
  | In_file [] | Module _ | Module_type | Parameter _ | Application _ ->
      Interface

(* Reports that a declaration of [name] at [span] is `deprecated`, as [later]
   says, and what is declared [first] is not, as [earlier] says. *)
let deprecated_agrees name span ~first ~earlier ~later st =
  match (earlier, later) with
  | None, Some (_ : Attributes.mark) ->
      report
        (Attributes.added_later name span ~attribute:"deprecated" ~first)
        st
  | None, None | Some _, (Some _ | None) -> st

(* The same for what is declared in the interface. What the module type of a body
   declares is not declared again in the body: the two need not agree, and
   [Interface] warns of what gets hidden. *)
let deprecated_agrees_with_interface name span ~earlier ~later st =
  match declared_by st with
  | Interface ->
      deprecated_agrees name span ~first:In_the_interface ~earlier ~later st
  | Module_type_of_functor | Module_type_of_module -> st

(* The first declaration in the `.clm` of a name that the interface has:

     `.clmi`                `.clm`
     int f();               int f() { return 1; }    f is complete now
     int f();               int f();                 still owed
     int f();               extern int f();          error, extern only here
     extern int f();        extern int f();          fine
     extern int f();        int f() { return 1; }    error, extern only there
     type T = int;          type T = int;            error, defined twice
     constexpr int f() {    int f();                 error, also as a
         return 1;                                   declaration
     }
     int f();               type f = int;            error, another kind *)
let implement name { role; kind; span; deprecated } (entity : entity) st =
  let declared_by = declared_by st in
  if entity.kind <> kind then
    st
    |> report (kind_differs ~declared_by name span ~declared_kind:entity.kind)
    |> complete name entity
  else
    let agrees =
      deprecated_agrees_with_interface name span ~earlier:entity.deprecated
        ~later:deprecated
    in
    match (entity.completeness, role) with
    | Defined, (Declares | Defines | Declares_extern) ->
        report (already_defined ~declared_by name span) st
    | Extern, (Declares | Defines) ->
        report (extern_only_in_interface name span) st
    | Needs_definition, Declares_extern ->
        st |> report (extern_not_in_interface name span) |> complete name entity
    | Needs_definition, Defines -> st |> agrees |> complete name entity
    | Needs_definition, Declares | Extern, Declares_extern -> agrees st

(* Whether two declarations in one file cannot both be there. A function can be
   declared any number of times and defined once, with `extern` in all of its
   declarations or in none. Anything else can be declared only once. *)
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

(* Only notes that the name of [declared] declares [entity], for an editor and for
   what is `deprecated`. *)
let note_declared_name ({ span; _ } : declared) entity st =
  note (Declares { span; entity }) st

(* Also notes that the name of [declared] declares [entity]. *)
let record name (declared : declared) (entity : entity) st =
  let st = note_declared_name declared entity st in
  { st with declared = Names.add name declared st.declared }

(* A definition stays the one on record, so that a second one clashes with it. *)
let declare_again name ~earlier (declared : declared) (entity : entity) st =
  let st =
    deprecated_agrees name declared.span ~first:In_this_file
      ~earlier:entity.deprecated ~later:declared.deprecated st
  in
  match (earlier.role, declared.role) with
  | Defines, _ -> note_declared_name declared entity st
  | (Declares | Declares_extern), Defines ->
      st |> complete name entity |> record name declared entity
  | (Declares | Declares_extern), (Declares | Declares_extern) ->
      record name declared entity st

(* Takes a declaration of [name], which is one of four:

     it clashes with one above        reported, and that one counts
     the interface has it             [implement]
     it is declared above, and fits   [declare_again]
     it is new                        [add_new], which gives it a symbol

   Each notes that the name declares the symbol that it has then, for an
   editor. One that clashes declares that of the one above. *)
let declare name declared st =
  match (Names.find_opt name st.declared, find name st.module_) with
  | Some earlier, found when clashes earlier declared -> (
      let st =
        report (declared_twice name declared.span ~earlier:earlier.span) st
      in
      match found with
      | Some (Known entity) -> note_declared_name declared entity st
      | Some (Unknown | Unusable _) | None -> st)
  | _, Some (Unknown | Unusable _) -> st
  | None, Some (Known entity) ->
      st |> implement name declared entity |> record name declared entity
  | Some earlier, Some (Known entity) ->
      declare_again name ~earlier declared entity st
  | _, None ->
      let symbol = new_symbol name st in
      let entity = new_entity symbol declared in
      st |> add_new name entity |> record name declared entity

(* A name as it is declared. [None] when it is missing or malformed, which the
   parser or the lexer has reported. *)
let declared_name (token : Token.t option) =
  match token with
  | None -> None
  | Some token ->
      Token.name token |> Option.map (fun name -> (name, token.span))

let declare_token token ~kind ~role ~attributes st =
  match declared_name token with
  | Some (name, span) ->
      let deprecated = Attributes.deprecated attributes in
      declare name { role; kind; span; deprecated } st
  | None -> st

(* As in C, the enumerators of a type are declared where the type is written. *)
let enumerators ty st =
  ty
  |> Option.fold ~none:[] ~some:Type.enumerators
  |> List.fold ~init:st (fun st enumerator ->
      declare_token
        (Enumerator.name enumerator)
        ~kind:Constant ~role:Defines
        ~attributes:(Enumerator.attributes enumerator)
        st)

(* What `constexpr` does to a declaration: a variable becomes a constant, and a
   function can run at compile time. Where it does nothing yet, [what] names
   the declaration, with its verb. *)
type constexpr =
  | Makes_a_constant
  | Runs_at_compile_time
  | Not_implemented_yet of string
  | Rejected of (Source.Span.t -> Diagnostic.t)

let each_specifier tokens ~constexpr st =
  tokens
  |> List.fold ~init:st (fun st (token : Token.t) ->
      match (token.kind, constexpr) with
      | Extern, _ | Constexpr, (Makes_a_constant | Runs_at_compile_time) -> st
      | Constexpr, Not_implemented_yet what ->
          not_implemented token.span what st
      | Constexpr, Rejected diagnostic -> report (diagnostic token.span) st
      | kind, _ ->
          not_implemented token.span
            (Format.asprintf "`%a` at module level is" Token.pp_kind kind)
            st)

(* A function runs at compile time where it is defined, in a `.clm` or in a
   `.clmi`. The module type of a functor's parameter is not decided
   ([DESIGN.md], "`constexpr` functions"). *)
let function_constexpr decl ~extern st =
  match (extern, Fn_decl.body decl, st.container, st.owner) with
  | true, _, _, _ -> Not_implemented_yet "a `constexpr` function of C is"
  | false, _, Module_type, _ ->
      Rejected
        (fun span ->
          Diagnostic.not_decided span
            "a `constexpr` function in a module type is")
  | false, None, Interface, _ -> Rejected constexpr_without_body_in_interface
  | false, Some _, Interface, _ -> Runs_at_compile_time
  | false, None, Implementation, _ ->
      Not_implemented_yet "a `constexpr` function declared without a body is"
  | false, Some _, Implementation, (In_file _ | Module _) ->
      Runs_at_compile_time
  | ( false,
      Some _,
      Implementation,
      (Module_type | Parameter _ | Functor _ | Application _) ) ->
      Not_implemented_yet "a `constexpr` function in a functor is"

(* A body that cannot be there is reported, and the function is then taken to be
   declared there. A `constexpr` function of an interface is defined there, also
   if its body is missing, which is reported. *)
let function_role decl place ~extern =
  match (extern, place, Fn_decl.body decl) with
  | true, _, _ -> Declares_extern
  | false, Implementation, Some _ -> Defines
  | false, Implementation, None | false, Module_type, _ -> Declares
  | false, Interface, _ ->
      if Fn_decl.is_constexpr decl then Defines else Declares

let misplaced_body decl ~extern st =
  match (Option.bind (Fn_decl.body decl) span, extern, st.container) with
  | Some span, true, _ -> report (extern_with_body span) st
  | Some _, false, Interface when Fn_decl.is_constexpr decl -> st
  | Some span, false, Interface -> report (body_in_interface span) st
  | Some span, false, Module_type -> report (body_in_module_type span) st
  | Some _, false, Implementation | None, _, _ -> st

let misplaced_initializer variable ~extern st =
  match
    ( Option.bind (Variable.initializer_ variable) expr_span,
      extern,
      st.container )
  with
  | Some span, true, _ -> report (extern_with_initializer span) st
  | Some span, false, Interface ->
      report (initializer_in ~place:"an interface" span) st
  | Some span, false, Module_type ->
      report (initializer_in ~place:"a module type" span) st
  | Some _, false, Implementation | None, _, _ -> st

(* A C symbol is one thing, and each application of a functor has functions and
   variables of its own. *)
let extern_in_functor decl ~extern st =
  match (extern, st.owner, span decl) with
  | true, Functor _, Some span -> report (extern_in_functor span) st
  | true, Functor _, None
  | true, (In_file _ | Module _ | Module_type | Parameter _ | Application _), _
  | false, _, _ ->
      st

let add_unknown token st =
  match declared_name token with
  | Some (name, _) -> add_entity name Unknown st
  | None -> st

(* Specifiers that cannot be together are one mistake. So [check], which reports
   what each of them asks of the declaration, is left out then, and the names
   become unknown instead of what [declare] makes of them:

     module type Config { static extern int SIZE = 1; }
     module impl { int SIZE = 2; }
     module checked : Config = impl;

   The value is wrong, and so is that `impl` has no `extern`, only if the
   `extern` is meant. *)
let declare_checked (specifiers : Storage_classes.t) ~check ~names ~declare st =
  match specifiers with
  | Fit_together -> st |> check |> declare
  | Syntax_error -> declare st
  | Wrong error ->
      names
      |> List.fold ~init:(report error st) (fun st name -> add_unknown name st)

let function_ decl st =
  let name = Fn_decl.name decl in
  match Fn_decl.type_params decl with
  | param :: _ ->
      st
      |> not_implemented_node param "generic functions are"
      |> add_unknown name
  | [] ->
      let extern = Fn_decl.is_extern decl in
      let role = function_role decl st.container ~extern in
      let check st =
        each_specifier
          (Fn_decl.storage_specifiers decl)
          ~constexpr:(function_constexpr decl ~extern st)
          st
        |> misplaced_body decl ~extern
        |> extern_in_functor decl ~extern
      in
      declare_checked
        (Storage_classes.of_function decl)
        ~check ~names:[ name ]
        ~declare:
          (declare_token name ~kind:Function ~role
             ~attributes:(Fn_decl.attributes decl))
        st

let variable_role st ~extern =
  match (extern, st.container) with
  | true, _ -> Declares_extern
  | false, (Interface | Module_type) -> Declares
  | false, Implementation -> Defines

let missing_value variable st =
  match (Variable.initializer_ variable, span variable) with
  | None, Some span -> report (constant_without_value span) st
  | Some _, _ | None, None -> st

let variables decl st =
  let extern = Var_decl.is_extern decl in
  let variables = Var_decl.variables decl in
  let each f st = variables |> List.fold ~init:st (fun st v -> f v st) in
  let check_specifiers =
    each_specifier
      (Var_decl.storage_specifiers decl)
      ~constexpr:Makes_a_constant
  in
  (* A constant has its value where it is declared, also in an interface and in a
     module type, so it is defined there and the module inherits it. *)
  let kind, role, check_each =
    if Var_decl.is_constexpr decl then (Constant, Defines, each missing_value)
    else
      ( Variable,
        variable_role st ~extern,
        fun st ->
          st
          |> extern_in_functor decl ~extern
          |> each (fun v -> misplaced_initializer v ~extern) )
  in
  st
  |> enumerators (Var_decl.ty decl)
  |> declare_checked
       (Storage_classes.of_variables decl)
       ~check:(fun st -> st |> check_specifiers |> check_each)
       ~names:(List.map Variable.name variables)
       ~declare:
         (each (fun v ->
              declare_token (Variable.name v) ~kind ~role
                ~attributes:(Var_decl.attributes decl)))

let abstract_type decl name st =
  match (st.container, span decl) with
  | (Interface | Module_type), _ ->
      declare_token name ~kind:Type ~role:Declares
        ~attributes:(Type_def.attributes decl) st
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
      st
      |> declare_token name ~kind:Type ~role:Defines
           ~attributes:(Type_def.attributes decl)
      |> enumerators ty

(* Modules *)

(* Whether a name can be given to a module or a module type here. [bound] is
   what it already is in the module. *)
let can_declare name span ~declared_by ~declared ~bound ~used =
  match
    (Names.find_opt name declared, Names.find_opt name bound, used name)
  with
  | Some earlier, _, _
  | ( None,
      (Some Unknown | None),
      Some { entry = Known _ | Unusable _; span = earlier; _ } ) ->
      Error (declared_twice name span ~earlier)
  | None, Some (Known _ | Unusable _), _ ->
      Error (already_defined ~declared_by name span)
  | None, (Some Unknown | None), (Some { entry = Unknown; _ } | None) -> Ok ()

let declaring token st ~can_declare ~add =
  match declared_name token with
  | None -> st
  | Some (name, span) -> (
      match can_declare name span with
      | Ok () -> add name span
      | Error diagnostic -> report diagnostic st)

(* Notes that the name [name] at [span] declares the module or the functor that
   it stands for in [st] from here on, if that is known. *)
let note_module_name ~naming name span st =
  match find_module ~loaded:st.loaded name st.module_ with
  | Some (Known module_) ->
      note
        (Declares_module
           {
             span;
             name;
             module_;
             owner = st.owner;
             naming;
             bound_in = st.module_;
           })
        st
  | Some (Unknown | Unusable _) | None -> st

(* Notes the name [name] at [span] of a definition of what the interface, or the
   module type of the body, declares as [declared_as], once the definition is
   bound, if it is known. An alias there, as `module again = cell;`, is noted
   with what is declared, and not with `cell`, as it is the one declaration of
   the [.clm] that defines `again`. Any other declaration is noted with what it
   makes, as [note_module_name] does. *)
let note_definition_name ~naming name span (declared_as : module_ entry) st =
  match (naming, declared_as, Names.find_opt name st.module_.modules) with
  | (Alias | Defines_declared), Known module_, Some (Known _) ->
      note
        (Declares_module
           {
             span;
             name;
             module_;
             owner = st.owner;
             naming = Defines_declared;
             bound_in = st.module_;
           })
        st
  | (Alias | Defines_declared), (Unknown | Unusable _), _
  | (Alias | Defines_declared), Known _, (Some (Unknown | Unusable _) | None) ->
      st
  | Made_here, _, _ -> note_module_name ~naming name span st

(* Notes that the name [name] at [span] declares the module type [entry], if
   that is known. *)
let note_module_type_name ~naming name span (entry : t entry) st =
  match entry with
  | Known declares ->
      note
        (Declares_module_type
           {
             span;
             name;
             declares;
             owner = st.owner;
             naming;
             bound_in = st.module_;
           })
        st
  | Unknown | Unusable _ -> st

let with_mark name mark marks =
  Option.fold mark ~none:marks ~some:(fun mark -> Names.add name mark marks)

let add_module token entry ~completeness ~naming ~deprecated st =
  let ({ modules; undefined_modules; used; _ } as module_) = st.module_ in
  declaring token st
    ~can_declare:
      (can_declare ~declared_by:(declared_by st) ~declared:st.declared_modules
         ~bound:st.interface_modules ~used:(fun name ->
           Names.find_opt name used.named_modules))
    ~add:(fun name span ->
      let modules =
        Names.add name (place_entry ~loaded:st.loaded entry) modules
      in
      let undefined_modules =
        match completeness with
        | Needs_definition -> String.Set.add name undefined_modules
        | Defined | Extern -> undefined_modules
      in
      {
        st with
        module_ =
          {
            module_ with
            modules;
            undefined_modules;
            deprecated_modules =
              with_mark name deprecated module_.deprecated_modules;
          };
        declared_modules = Names.add name span st.declared_modules;
      }
      |> note_module_name ~naming name span)

let add_module_type token entry ~naming ~deprecated st =
  let ({ module_types; used; _ } as module_) = st.module_ in
  declaring token st
    ~can_declare:
      (can_declare ~declared_by:(declared_by st)
         ~declared:st.declared_module_types ~bound:module_types
         ~used:(fun name -> Names.find_opt name used.named_module_types))
    ~add:(fun name span ->
      let module_types = Names.add name entry module_types in
      {
        st with
        module_ =
          {
            module_ with
            module_types;
            deprecated_module_types =
              with_mark name deprecated module_.deprecated_module_types;
          };
        declared_module_types = Names.add name span st.declared_module_types;
      }
      |> note_module_type_name ~naming name span entry)

let not_found file span =
  match file with
  | Module name -> module_not_found name span
  | Headers _ -> invalid_arg "the driver finds every header, or says why not"

let included_file include_ file span =
  match include_ file with
  | Included m -> Ok (Some m)
  | Leads_to_root -> Ok None
  | Not_found -> Error (not_found file span)
  | Cycle ids -> Error (include_cycle ids span)
  | Headers_failed errors -> Error (headers_failed errors span)

(* The module an [#include] denotes, or what is wrong with it. *)
let included include_ macro span =
  match Include.of_macro macro with
  | Module name -> included_file include_ (Module name) span
  | C_headers names -> included_file include_ (Headers names) span
  | Source_extension extension -> Error (source_extension extension span)
  | Several_modules -> Error (several_modules span)
  | Malformed -> Error (malformed_include span)

let known_or_report st = function
  | Ok (Some found) -> (Known found, st)
  | Ok None -> (Unknown, st)
  | Error diagnostic -> (Unknown, report diagnostic st)

let included_here st = function
  | C_module { files; loaded } ->
      ( Loaded.headers ~files ~included_by:st.module_.id loaded,
        { st with loaded } )
  | File_module { module_id; loaded } ->
      (Loaded.at (File module_id) loaded, { st with loaded })

let included_entry include_ macro st =
  match span macro with
  | None -> (Unknown, st)
  | Some span -> (
      match included include_ macro span |> known_or_report st with
      | Known found, st ->
          let m, st = included_here st found in
          (Known (Plain m), st)
      | ((Unknown | Unusable _) as entry), st -> (entry, st))

let module_type_span = function
  | Mt_path node -> span node
  | Mt_with node -> span node
  | Mt_body node -> span node
  | Mt_error node -> span node

type included_module = { name : module_name; at : Source.Span.t }

let included_module = function
  | Me_macro macro when Include.is_include macro -> (
      match (Include.of_macro macro, span macro) with
      | Module name, Some at -> Some { name; at }
      | Module _, None
      | (C_headers _ | Source_extension _ | Several_modules | Malformed), _ ->
          None)
  | Me_macro _ | Me_path _ | Me_apply _ | Me_switch _ | Me_error _ -> None

let rec applies_functor = function
  | Decl_module decl -> (
      match Module_decl.form decl with
      | Some (Module_bound (Me_apply _)) -> true
      | Some (Module_with_body body) ->
          List.exists applies_functor (Module_body.decls body)
      | Some
          ( Module_bound (Me_path _ | Me_macro _ | Me_switch _ | Me_error _)
          | Functor_with_body _ | Functor_declared _ | Module_declared )
      | None ->
          false)
  | Decl_type _ | Decl_var _ | Decl_fn _ | Decl_static_assert _ | Decl_macro _
  | Decl_attr _ | Decl_using _ | Decl_module_type _ | Decl_error _ ->
      false

let rec included_modules = function
  | Decl_module decl -> (
      let by_module_type =
        Module_decl.ascription decl
        |> Option.and_then Module_ascription.module_type
        |> included_by_module_type
      in
      match Module_decl.form decl with
      | Some (Module_bound expr) ->
          by_module_type @ Option.to_list (included_module expr)
      | Some (Module_with_body body) ->
          by_module_type
          @ List.concat_map included_modules (Module_body.decls body)
      | Some (Functor_with_body { params; body }) ->
          by_module_type
          @ List.concat_map included_by_parameter params
          @ List.concat_map included_modules (Module_body.decls body)
      | Some (Functor_declared params) ->
          by_module_type @ List.concat_map included_by_parameter params
      | Some Module_declared | None -> by_module_type)
  | Decl_module_type decl ->
      included_by_module_type (Module_type_decl.module_type decl)
  | Decl_type _ | Decl_var _ | Decl_fn _ | Decl_static_assert _ | Decl_macro _
  | Decl_attr _ | Decl_using _ | Decl_error _ ->
      []

and included_by_parameter param =
  included_by_module_type (Functor_param.module_type param)

and included_by_module_type = function
  | Some (Mt_body body) -> List.concat_map included_modules (Mt_body.decls body)
  | Some (Mt_path _ | Mt_with _ | Mt_error _) | None -> []

(* The module or functor at [segments], with the state that notes the path. *)
let look_up_and_note_module segments st =
  let looked_up =
    module_of_path ~loaded:st.loaded ~first_named:st.first_named segments
      st.module_
  in
  (looked_up.found, note_path (fun found -> Module_path found) looked_up st)

let named_module path st =
  let found, st =
    look_up_and_note_module
      (path |> Option.fold ~none:[] ~some:Path.segments)
      st
  in
  known_or_report st found

(* What [expr] stands for where only a module can be. *)
let without_functor expr (entry, st) =
  match (entry, expr) with
  | Known (Plain module_), _ -> (Known module_, st)
  | Known (Functor _ as functor_), Me_path path -> (
      let segments =
        Me_path.path path |> Option.fold ~none:[] ~some:Path.segments
      in
      match List.rev segments with
      | [] -> failwith "a functor with no name"
      | last :: _ ->
          Ok (Some functor_) |> plain_module last |> known_or_report st)
  | Known (Functor _), (Me_macro _ | Me_apply _ | Me_switch _ | Me_error _) ->
      failwith "a functor that no path names"
  | ((Unknown | Unusable _) as entry), _ -> (entry, st)

let write_down_at ({ start; _ } : Source.Span.t) written st =
  let module_ = st.module_ in
  let written = Source.Offset.Map.add start written module_.written in
  { st with module_ = { module_ with written } }

let add_defined_by_another ({ functor_id; _ } as defined : defined_by_another)
    st =
  let ({ defined_by_others; _ } as module_) = st.module_ in
  let defined_by_others =
    Functor_map.add functor_id defined defined_by_others
  in
  { st with module_ = { module_ with defined_by_others } }

let write_down node written st =
  match span node with None -> st | Some span -> write_down_at span written st

(* What the parameters of a functor are, as if the file defined them. *)
let with_arguments ~loaded arguments definitions =
  List.fold ~init:definitions
    (fun definitions ({ parameter; given; _ } : argument) ->
      Name_matching.define ~loaded ~declared:parameter
        ~implementation:(Loaded.at given loaded) definitions)
    arguments

let path_text path =
  Path.segments path |> List.filter_map Token.name |> String.concat "::"

(* The instance that [module_] is, if the file has no definition of it yet. *)
let awaited_instance ({ awaited; _ } : Name_matching.definitions) module_ =
  match instance_id module_ with
  | Some id when Instance_id.Set.mem id awaited.instances -> Some id
  | Some _ | None -> None

(* The definition further down in the file of the module of the instance [id], or
   of one that it is in. In a body in braces, it can be below in the file around
   that. If there is none, the definition has a mistake or is missing, which is
   reported there. *)
let rec definition_below { loaded; awaited_modules; first_named; outer; _ } id =
  let is_it ({ other; _ } : paired) =
    instance_id other |> Option.exists (Instance_id.equal id)
  in
  let is_or_has = function
    | Known (Plain declared) ->
        pair_with ~loaded declared declared |> List.exists is_it
    | Known (Functor _) | Unknown | Unusable _ -> false
  in
  Names.bindings awaited_modules
  |> List.find_map (fun (name, { declared_as; _ }) ->
      match Names.find_opt name first_named.for_modules with
      | Some _ as given when is_or_has declared_as -> given
      | Some _ | None -> None)
  |> function
  | Some _ as found -> found
  | None -> Option.and_then (fun outer -> definition_below outer id) outer

(* Whether the instance [id] is in a module that the file does not define rightly:

     lib.clmi    module t : Shape;
                 module s : { module inner = t; };
     lib.clm     module s = users;           its `inner` is not `shape`
                 module a = cell(s::inner);
                 module t = shape;

   `s::inner` is `t` only because `s` is what the interface declares after the
   mistake. *)
let is_in_undefined_module { module_ = { modules; undefined_modules; _ }; _ } id
    =
  let rec is_or_has = function
    | Known
        (Here
           (Plain
              ({
                 bodies = Instance { instance; _ } | Module_body { instance; _ };
                 _;
               } as declared))) ->
        Instance_id.equal instance id
        || Names.exists (fun _ -> is_or_has) declared.modules
    | Known
        ( File _ | Headers _
        | Here (Plain { bodies = Of_file | Written_in _; _ } | Functor _) )
    | Unknown | Unusable _ ->
        false
  in
  undefined_modules
  |> String.Set.exists (fun name ->
      Names.find_opt name modules |> Option.exists is_or_has)

(* The module that [path] names as an argument. *)
let argument_module path st =
  match List.rev (Path.segments path) with
  | [] -> (Unknown, st)
  | last :: _ -> (
      let found, st = look_up_and_note_module (Path.segments path) st in
      let found, st = plain_module last found |> known_or_report st in
      match (found, span path) with
      | (Unknown | Unusable _), _ -> (Unknown, st)
      | Known named, _ -> (
          let module_ =
            Name_matching.follow ~loaded:st.loaded st.definitions named
          in
          let is_by_mistake id =
            is_in_undefined_module st id
            || instance_id named |> Option.exists (is_in_undefined_module st)
          in
          match awaited_instance st.definitions module_ with
          | None -> (Known module_, st)
          | Some id when is_by_mistake id -> (Unknown, st)
          | Some id -> (
              match (definition_below st id, Token.name last, span path) with
              | Some { by; at = defined }, Some name, Some at ->
                  ( Unknown,
                    report (used_before_defined name at ~of_:by ~defined) st )
              | _ -> (Unknown, st))))

(* Whether something is not known of [given] that its parameter, a [wanted], has as
   a module or a functor. The mistake is reported where [given] is written, as for
   these two:

     wanted                       given
     module inner : Shape;        module inner = no_such_module;
     module f(e : Any) : Shape;   module f(e : no_such::Any) { ... } *)
let rec has_unknown_module ~loaded ~(wanted : t) given =
  wanted.undefined_modules
  |> String.Set.exists (fun name ->
      match
        (find_module ~loaded name wanted, find_module ~loaded name given)
      with
      | Some (Known (Plain wanted)), Some (Known (Plain given)) ->
          has_unknown_module ~loaded ~wanted given
      | Some (Known (Functor wanted)), Some (Known (Functor given)) ->
          has_reported_parameter wanted
          || has_reported_parameter given
          || has_unknown_module ~loaded ~wanted:wanted.makes given.makes
      | Some (Known _), Some (Unknown | Unusable _) -> true
      | _, _ -> false)

and has_reported_parameter { takes; _ } =
  Iarray.exists (function Reported -> true | Module_of _ -> false) takes

(* Compares the arguments with the module types of the parameters, one after the
   other, as in

     module type Holds {
         module order : Ord;
         module type In { module o = order; }
     }
     module pair(a : Holds, b : a::In) { }

   where the `o` of the second has to be the `order` of the first. It gives
   [None] if something has been reported. *)
let matched_arguments ~around takes paths st =
  let match_one (matched, st) (taken, path) =
    let entry, st = argument_module path st in
    let loaded = st.loaded in
    match (matched, taken, entry, span path) with
    | Some before, Module_of { result = parameter; _ }, Known given, Some at
      -> (
        let definitions =
          Name_matching.with_modules_around around st.definitions
          |> with_arguments ~loaded before
        in
        match
          Name_matching.mismatches ~loaded ~asked_by:Given_module_type ~at
            ~definitions ~module_type:parameter ~implementation:given
        with
        | _ :: _ as unmatched ->
            (None, List.fold ~init:st (Fun.flip report) unmatched)
        | [] when has_unknown_module ~loaded ~wanted:parameter given ->
            (None, st)
        | [] ->
            let argument = Argument.make ~loaded ~parameter ~given ~at in
            let comparison =
              {
                module_type = parameter;
                implementation = given;
                at;
                asked_by = Given_module_type;
                defines = None;
                before;
                around;
              }
            in
            ( Some (before @ [ argument ]),
              { st with comparisons = comparison :: st.comparisons } ))
    | _ -> (None, st)
  in
  Iarray.combine takes paths |> Iarray.fold_left match_one (Some [], st)

(* The parameters of [declared], as the arguments of [found]. It is [None] if one
   of them was reported. *)
let parameters_as_arguments ~loaded ~(declared : applicable)
    ~(found : applicable) ~at =
  let argument declared found =
    match (declared, found) with
    | Module_of { result = given; _ }, Module_of { result = parameter; _ } ->
        Some (Argument.make ~loaded ~parameter ~given ~at)
    | Reported, _ | _, Reported -> None
  in
  let arguments =
    Iarray.map2 argument declared.takes found.takes |> Iarray.to_list
  in
  if List.exists Option.is_none arguments then None
  else Some (List.filter_map Fun.id arguments)

(* `cell(int_ord)`, once each argument is what its parameter asks for. [owner] is
   what the names in the result belong to. *)
let rec make_application ~at ~owner
    { functor_; makes = contents; takes = _; around } arguments st =
  let application : Symbol.Application.t =
    Symbol.Application.make functor_ (List.map Argument.identity arguments)
  in
  let { id; next_index; _ } = st.module_ in
  let ({ result; applied_again; shown_functors; next_index } : Instance.applied)
      =
    Instance.apply ~loaded:st.loaded contents ~around ~arguments ~application
      ~at ~id ~owner ~next_index
  in
  let given_functors, st =
    { st with module_ = { st.module_ with next_index } }
    |> functors_given arguments
  in
  ( Module_contents.application ~loaded:st.loaded application ~contents ~around
      ~arguments ~result ~applied_again ~shown_functors ~given_functors ~at,
    st )

(* What each functor in a parameter is in the argument. *)
and functors_given arguments st =
  let given_in st ({ parameter; given; at; _ } : argument) =
    functors_defined_as parameter ~is_sealed:false
      ~implementation:(Loaded.at given st.loaded)
      ~within:None ~path:[] ~at st
  in
  let st, definitions = List.fold_left_map given_in st arguments in
  (List.concat definitions, st)

(* What each functor that [declared] has is in the [implementation]. A functor in
   there can make a module with functors in turn, which come after it:

     module type Makes {
         module outer(elem : Ord) : { module inner(other : Ord) : Any; };
     }
     module c : Makes = coll;

     c::outer           coll::outer(elem)
     c::outer::inner    coll::outer(elem)::inner(other) *)
and functors_defined_as declared ~is_sealed ~implementation ~within ~path ~at st
    =
  let define st (functors : paired_functor) =
    let functors = { functors with path = path @ functors.path } in
    match definition_as_functor functors ~is_sealed ~within ~at st with
    | Some (({ definition; path; _ } as defined), st) ->
        let st, inside =
          functors_defined_as definition.declared ~is_sealed
            ~implementation:definition.shown ~within:(Some definition.declared)
            ~path ~at st
        in
        (st, defined :: inside)
    | None -> (st, [])
  in
  let st, definitions =
    pair_with ~loaded:st.loaded declared implementation
    |> List.concat_map (paired_functors ~loaded:st.loaded)
    |> List.fold_left_map define st
  in
  (st, List.concat definitions)

(* {!definition_by_another} with the parameters of the first functor. It is [None]
   if one of these was reported. *)
and definition_as_functor ({ declared; other = found; _ } as functors)
    ~is_sealed ~within ~at st =
  parameters_as_arguments ~loaded:st.loaded ~declared ~found ~at
  |> Option.map (fun arguments ->
      definition_by_another functors ~is_sealed ~within ~at arguments st)

(* That the first of the two functors is defined as the second, as if it had a
   body that applies that to its parameters. [arguments] are those. *)
and definition_by_another ({ path; declared; other = found } : paired_functor)
    ~is_sealed ~within ~at arguments st =
  let owner = owner_in_functor declared.functor_ in
  let application, st = make_application ~at ~owner found arguments st in
  let definition : functor_definition =
    {
      arguments = [];
      declared = declared.makes;
      shown = application.result;
      at;
    }
  in
  ( {
      functor_id = declared.functor_;
      path;
      within;
      is_sealed;
      definition;
      application;
    },
    st )

let apply_functor node ~at ~name ({ takes; functor_; around; _ } as applicable)
    st =
  let paths = Iarray.of_list (Me_apply.args node) in
  let wanted = Iarray.length takes and found = Iarray.length paths in
  (* The parser has reported an application to nothing. *)
  if found = 0 then (Unknown, st)
  else if wanted <> found then
    ( Unknown,
      report (wrong_number_of_arguments functor_.name at ~wanted ~found) st )
  else
    match matched_arguments ~around takes paths st with
    | Some arguments, st ->
        let owner = Symbol.Owner.inside st.owner name in
        let application, st =
          make_application ~at ~owner applicable arguments st
        in
        ( Known (Plain application.result),
          write_down_at at (Applied_functor application) st )
    | None, st -> (Unknown, st)

(* The functor whose body this is, or one around that, if [path] is a name for it,
   where [found] is what [path] leads to. That is not among the names that the body
   sees, as an alias in there sees only what is above it. But a file that includes
   this one can have another name for it. *)
let own_functor path found st =
  let is_it ({ name; _ } as own : Symbol.Application.functor_) =
    match (found, Path.segments path) with
    | Ok (Some (Functor { functor_; _ })), _ ->
        Symbol.Application.equal_functors own functor_
    | Error _, [ only ] -> Token.name only |> Option.exists (String.equal name)
    | (Ok (Some (Plain _) | None) | Error _), _ -> false
  in
  functor_around st
  |> Option.fold ~none:[] ~some:(fun own ->
      own :: Symbol.Application.functors_around own)
  |> List.find_opt is_it

(* The error for an application of [own], which the body that is being read is a
   part of. *)
let applied_in_own_body (own : Symbol.Application.functor_) ~at st =
  match functor_around st with
  | Some inside when not (Symbol.Application.equal_functors own inside) ->
      Applied_in_own_body.by_functor_inside ~name:own.name ~inside:inside.name
        at
  | Some _ | None -> Applied_in_own_body.by_itself ~name:own.name at

let application decl node st =
  match
    (Me_apply.functor_ node, span node, declared_name (Module_decl.name decl))
  with
  | Some path, Some at, Some (name, _) -> (
      let found, st = look_up_and_note_module (Path.segments path) st in
      match (own_functor path found st, found, span path) with
      | Some own, _, Some at ->
          (Unknown, report (applied_in_own_body own ~at st) st)
      | _, Ok (Some (Plain _)), Some span ->
          (Unknown, report (applied_to_module (path_text path) span) st)
      | _, Ok (Some (Functor applicable)), _ -> (
          match (st.container, st.owner) with
          | Interface, _ ->
              (Unknown, report (applied_in ~place:"an interface" ~name at) st)
          | Module_type, _ ->
              (Unknown, report (applied_in ~place:"a module type" ~name at) st)
          | Implementation, (In_file _ | Functor _) ->
              apply_functor node ~at ~name applicable st
          | ( Implementation,
              (Parameter _ | Module _ | Module_type | Application _) ) ->
              failwith "an application in neither a file nor a functor")
      | _, Ok (Some (Plain _)), None | _, Ok None, _ -> (Unknown, st)
      | _, Error diagnostic, _ -> (Unknown, report diagnostic st))
  | _ -> (Unknown, st)

(* What the declaration binds its name to. *)
let bound include_ decl expr st =
  let not_implemented what = (Unknown, not_implemented_node decl what st) in
  match expr with
  | Me_macro macro when Include.is_include macro ->
      included_entry include_ macro st
  | Me_macro _ -> not_implemented "this macro as a module is"
  | Me_path path -> named_module (Me_path.path path) st
  | Me_apply node -> application decl node st
  | Me_switch _ -> not_implemented "module switches are"
  | Me_error _ -> (Unknown, st)

let declaration st = function
  | Decl_fn decl -> function_ decl st
  | Decl_var decl -> variables decl st
  | Decl_type decl -> type_ decl st
  | Decl_static_assert decl -> not_implemented_node decl "`static_assert` is" st
  | Decl_macro decl ->
      not_implemented_node decl "macros that expand to declarations are" st
  | Decl_module _ | Decl_module_type _ | Decl_using _ | Decl_attr _
  | Decl_error _ ->
      st

let taken_by_file st : Using_names.taken =
  let earlier name declared_at bound =
    match (declared_at, bound name st.module_) with
    | Some span, _ -> Some (Using_names.Declared_at span)
    | None, Some (Known _ | Unusable _) ->
        Some (Using_names.Declared_in (declared_by st))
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
        earlier name (Names.find_opt name st.declared_modules) (fun name _ ->
            Names.find_opt name st.interface_modules));
    module_type =
      (fun name ->
        earlier name
          (Names.find_opt name st.declared_module_types)
          find_module_type);
  }

let use decl st =
  let ({ used; diagnostics; module_path; names_named } : Using_names.brought_in)
      =
    Using_names.bring_in ~loaded:st.loaded ~taken:(taken_by_file st)
      ~first_named:st.first_named decl st.module_
  in
  { st with module_ = { st.module_ with used } }
  |> List.fold_right report diagnostics
  |> Option.fold module_path ~none:Fun.id ~some:(fun module_path ->
      note_path (fun found -> Module_path found) module_path)
  |> fun st ->
  List.fold_left (fun st named -> note (Brings_in named) st) st names_named

(* Module types *)

let instantiate ?arguments base ~owner st =
  let { id; next_index; _ } = st.module_ in
  let ({ instance; next_index } : Instance.made) =
    Instance.make ~loaded:st.loaded ?arguments base ~id ~owner ~next_index
  in
  (instance, { st with module_ = { st.module_ with next_index } })

type refined = {
  result : t;
  given : Source.Span.t Names.t;  (** the types that have been given *)
}

(* Notes what the name [span] in `S<N = T>` is in [base], which is `S`: an
   abstract type, or what a wrong `N` names there. *)
let note_refined base name span st =
  match find name base with
  | Some (Known { symbol; _ }) -> note (Refines { span; symbol }) st
  | Some (Unknown | Unusable _) | None -> st

(* Takes one `N = T` of `S<N = T>`, where [base] is `S`. `N` must be an abstract
   type of `S` that has not been given yet, and is complete from here on. `T` is
   for `Interface`. *)
let define_type base binding ({ result; given }, st) =
  match declared_name (Type_binding.name binding) with
  | None -> ({ result; given }, st)
  | Some (name, span) -> (
      let st = note_refined base name span st in
      let rejected diagnostic = ({ result; given }, report diagnostic st) in
      match (Names.find_opt name given, find name result) with
      | Some earlier, _ -> rejected (declared_twice name span ~earlier)
      | None, Some (Known ({ kind = Type; _ } as entity)) ->
          let entry = Known { entity with completeness = Defined } in
          let entities = Names.add name entry result.entities in
          let given_types = String.Set.add name result.given_types in
          ( {
              result = { result with entities; given_types };
              given = Names.add name span given;
            },
            st )
      | None, Some (Unknown | Unusable _) -> ({ result; given }, st)
      | None, (Some (Known { kind = Function | Variable | Constant; _ }) | None)
        ->
          rejected (no_type_to_define name span))

let named_module_type path st =
  let segments = path |> Option.fold ~none:[] ~some:Path.segments in
  let looked_up =
    module_type_of_path ~loaded:st.loaded ~first_named:st.first_named segments
      st.module_
  in
  let st = note_path (fun found -> Module_type_path found) looked_up st in
  known_or_report st looked_up.found

let refined node st =
  match named_module_type (Mt_with.path node) st with
  | Known base, st ->
      let instance, st = instantiate base ~owner:Module_type st in
      let { result; _ }, st =
        Mt_with.bindings node
        |> List.fold
             ~init:({ result = instance; given = Names.empty }, st)
             (fun refined binding -> define_type base binding refined)
      in
      (Known result, write_down node (Refined { base; result }) st)
  | ((Unknown | Unusable _) as entry), st -> (entry, st)

let compare_again comparison st =
  { st with comparisons = comparison :: st.comparisons }

(* Whether [implementation] has all the names of [module_type]. If not, that is
   reported. [before] is what the parameters are that it can name. *)
let has_all_of module_type ~asked_by ~before ~at implementation st =
  let loaded = st.loaded in
  let definitions = with_arguments ~loaded before st.definitions in
  match
    Name_matching.mismatches ~loaded ~asked_by ~at ~definitions ~module_type
      ~implementation
  with
  | _ :: _ as unmatched ->
      (false, List.fold ~init:st (Fun.flip report) unmatched)
  | [] ->
      ( true,
        compare_again
          {
            module_type;
            implementation;
            at;
            asked_by;
            defines = None;
            before;
            around = None;
          }
          st )

(* The instance of [base] that a module gets which is made from
   [implementation], or [None] if that has not all the names. *)
let matched_instance base ~owner ~at implementation st =
  match
    has_all_of base ~asked_by:Given_module_type ~before:[] ~at implementation st
  with
  | false, st -> (None, st)
  | true, st ->
      let result, st = instantiate base ~owner st in
      (Some result, st)

(* `module inner = elem;` in the body of a functor. An alias would be the whole
   argument once the functor is applied, with what the module type of `elem` does
   not have:

     module type Any { int f(); }
     module keep(elem : Any) { module inner = elem; }
     module a = keep(shape);                              a::inner::area

   So `inner` is a module of its own. A name for `inner` is an alias of it. *)
let name_parameter decl ~name ~at parameter st =
  let { id; next_index; _ } = st.module_ in
  let owner = Symbol.Owner.inside st.owner name in
  let ({ instance = result; next_index } : Instance.made) =
    Instance.of_parameter ~loaded:st.loaded parameter ~id ~owner ~next_index
  in
  ( Known (Plain result),
    { st with module_ = { st.module_ with next_index } }
    |> write_down decl (Named_parameter { parameter; result; at }) )

let type_names module_ =
  entities module_
  |> List.filter_map (fun ({ symbol; kind; _ } : entity) ->
      match kind with
      | Type -> Some (Symbol.name symbol)
      | Function | Variable | Constant -> None)

(* `deep::T` for a type in a module that [module_] declares, if it has any. *)
let type_inside ~loaded module_ =
  pair_with ~loaded module_ module_
  |> List.find_map (fun ({ path; declared; _ } : paired) ->
      match (path, type_names declared) with
      | [], _ | _, [] -> None
      | _ :: _, name :: _ -> Some (String.concat "::" (path @ [ name ])))

(* A module type says which module an alias in it is, and the argument is not
   known. *)
let alias_in_module_type path ~name ~at parameter st =
  let diagnostic =
    alias_of_parameter ~name ~parameter:(path_text path)
      ~types:(type_names parameter)
      ~type_inside:(type_inside ~loaded:st.loaded parameter)
      at
  in
  (Unknown, report diagnostic st)

(* `module again = order;` in a module type. *)
let named_alias module_ ~start st =
  let { id; next_index; _ } = st.module_ in
  let ({ instance; next_index } : Instance.made) =
    Instance.alias ~loaded:st.loaded
      { module_ = place ~loaded:st.loaded module_; start }
      ~id ~next_index
  in
  (Known (Plain instance), { st with module_ = { st.module_ with next_index } })

(* What `module name = path;` declares, where [entry] is what [path] stands for.
   It is an alias, but for a parameter and for a module that one declares:

     module pair(e : Holds, b : e::In) {       `In` has `module o = order;`
         module own = e::order;                a module of its own
         module again = b::o;                  an alias of `e::order`
     }

   In a module type, that is an error, and so is any other path to a module of a
   parameter that starts at one. Any other alias in a module type is known to be
   one, as a parameter with the module type can have another module there. *)
let bound_to_path decl path (entry, st) =
  let segments = Path.segments path in
  let alias_in_scope module_ st =
    match st.owner with
    | Module_type ->
        named_alias module_
          ~start:(Path_lookup.start ~loaded:st.loaded segments st.module_)
          st
    | In_file _ | Module _ | Functor _ | Parameter _ | Application _ ->
        (entry, st)
  in
  match (entry, declared_name (Module_decl.name decl), span path) with
  | ( Known
        (Plain
           ({
              bodies = Instance { owner = Parameter { path = inside; _ }; _ };
              _;
            } as module_)),
      Some (name, _),
      Some at ) -> (
      let is_parameter = match inside with [ _ ] -> true | _ -> false in
      match st.owner with
      | Functor _
        when is_parameter
             || Path_lookup.is_declared_there ~loaded:st.loaded segments
                  st.module_ ->
          name_parameter decl ~name ~at module_ st
      | Module_type
        when Path_lookup.starts_at_parameter ~loaded:st.loaded segments
               st.module_ ->
          alias_in_module_type path ~name ~at module_ st
      | Functor _ | Module_type -> alias_in_scope module_ st
      | In_file _ | Module _ | Parameter _ | Application _ ->
          failwith "a parameter that is named outside its functor")
  | Known (Plain module_), _, _ -> alias_in_scope module_ st
  | (Known (Functor _) | Unknown | Unusable _), _, _ -> (entry, st)

(* A module that is only declared, by its module type. *)
let declare_module decl ~name ~span base st =
  match st.container with
  | Implementation -> (Unknown, report (module_declared_here name span) st)
  | Interface | Module_type ->
      let owner = Symbol.Owner.inside st.owner name in
      let result, st = instantiate base ~owner st in
      (Known (Plain result), write_down decl (Declared { base; result }) st)

let bind_modules entries st =
  let modules =
    Names.union (fun _ entry _ -> Some entry) entries st.module_.modules
  in
  { st with module_ = { st.module_ with modules } }

let bind_awaited name { declared_as; aliases } st =
  bind_modules
    (Names.add name (place_entry ~loaded:st.loaded declared_as) aliases)
    st

let bind_unknown_modules names =
  bind_modules (Names.map (fun _ -> Unknown) names)

(* An alias can be of a module inside the one that is declared, and gets the names
   of what was found for that. *)
let with_unknown_names ~loaded ~found { declared_as; aliases } =
  let from_found =
    match (declared_as, found) with
    | Known (Plain declared), Known found ->
        let found_for =
          pair_with ~loaded declared found
          |> List.filter_map (fun ({ declared; other; _ } : paired) ->
              instance_id declared |> Option.map (fun id -> (id, other)))
          |> Instance_id.Map.of_list
        in
        fun declared ->
          instance_id declared
          |> Option.and_then (fun id -> Instance_id.Map.find_opt id found_for)
          |> Option.fold ~none:declared ~some:(fun found ->
              Unknown_names.add_from ~loaded found declared)
    | _, (Unknown | Unusable _) -> Unknown_names.with_any_name ~loaded
    | (Known (Functor _) | Unknown | Unusable _), Known _ -> Fun.id
  in
  let add = function
    | Known (Plain declared) -> Known (Plain (from_found declared))
    | (Known (Functor _) | Unknown | Unusable _) as entry -> entry
  in
  let add_to_alias alias =
    entry_at ~loaded alias |> add |> place_entry ~loaded
  in
  { declared_as = add declared_as; aliases = Names.map add_to_alias aliases }

(* For a module that the file does not define, or not rightly, which is reported. It
   is there as the interface declares it, and which types it has is not known.

   In the body of a functor or a module the name is unknown, as it can be the one
   of a parameter or of the file too, whose types the module type can have:

     module cell(order : Ord) : S<Key = order::Key> {
         module order = no_such_module;
         type Key = order::Key;               not another type than in `S<...>`
     }

   A name that only [found] has, which it was defined as, is unknown. So is any
   other name if [found] is unknown. With no definition at all, [found] is [None]
   and the names are those of the interface. *)
let leave_undefined name awaited ~found st =
  match st.owner with
  | Functor _ | In_file (_ :: _) ->
      st |> bind_unknown_modules (Names.add name Unknown awaited.aliases)
  | In_file [] | Module _ | Module_type | Parameter _ | Application _ ->
      let undefined_modules =
        String.Set.add name st.module_.undefined_modules
      in
      { st with module_ = { st.module_ with undefined_modules } }
      |> bind_awaited name
           (Option.fold ~none:awaited
              ~some:(fun found ->
                with_unknown_names ~loaded:st.loaded ~found awaited)
              found)

(* Whether two readings of the file, or of the body of a functor, found one module
   for a definition of what is [declared], with the same modules in it. *)
let found_again ~loaded ~declared earlier now =
  let is_same ({ other = a; _ } : paired) ({ other = b; _ } : paired) =
    match (a.bodies, b.bodies) with
    | ( Instance { instance = a; owner = a_owner; _ },
        Instance { instance = b; owner = b_owner; _ } ) ->
        Instance_id.equal a b
        && Option.equal Symbol.Application.equal
             (Symbol.Owner.application a_owner)
             (Symbol.Owner.application b_owner)
    | Module_body { instance = a; _ }, Module_body { instance = b; _ } ->
        Instance_id.equal a b
    | Instance _, (Of_file | Written_in _ | Module_body _)
    | Module_body _, (Of_file | Written_in _ | Instance _)
    | (Of_file | Written_in _), (Instance _ | Module_body _) ->
        false
    | (Of_file | Written_in _), (Of_file | Written_in _) ->
        Module_id.equal a.id b.id
  in
  List.equal is_same
    (pair_with ~loaded declared earlier)
    (pair_with ~loaded declared now)

(* What earlier readings found wrong in the definition of [name]. It is forgotten
   if the module is another one now:

     module s = users;       wrong, and so what the interface declares from now on
     module s2 = s;          was `users` too, and is that one now *)
let known_to_be_wrong name comparison st =
  let set wrong_definition =
    let wrong_definitions =
      Names.update name (fun _ -> wrong_definition) st.wrong_definitions
    in
    { st with wrong_definitions }
  in
  match (Names.find_opt name st.wrong_definitions, comparison) with
  | None, _ -> (None, st)
  | Some (Confirmed diagnostics), _ -> (Some diagnostics, st)
  | Some (Found_once { comparison = earlier; diagnostics }), Some comparison
    when found_again ~loaded:st.loaded ~declared:comparison.module_type
           earlier.implementation comparison.implementation ->
      (Some diagnostics, set (Some (Found_again { comparison; diagnostics })))
  | Some (Found_once _), _ -> (None, set None)
  | Some (Found_again _), _ -> failwith "a module that is defined twice"

(* Whether [functor_] is defined as [declared], also through others:

     lib.clmi    module f(e : Any) : Any;
                 module g(e : Any) : Any;
     lib.clm     module f = a::lib::g;       where `a` includes `lib`
                 module g = a::lib::f; *)
let is_defined_as definitions ~declared functor_ =
  let rec follow functor_ =
    Symbol.Application.equal_functors functor_ declared
    || Functor_map.find_opt functor_ definitions
       |> Option.exists
            (fun
              ({ application = { application_id; _ }; _ } : defined_by_another)
            -> follow application_id.functor_)
  in
  follow functor_

(* Writes down what the functors in [module_] are, which has a module
   type:

     module type Collections {
         module sorted(elem : Ord) : SetOf<Key = elem::Key>;
     }
     module c : Collections = coll;           `c::sorted` is `coll::sorted` *)
let define_functors_in module_ ~is_sealed ~implementation ~at st =
  let st, definitions =
    functors_defined_as module_ ~is_sealed ~implementation
      ~within:(Some module_) ~path:[] ~at st
  in
  List.fold_right add_defined_by_another definitions st

(* Whether [implementation] leads back to [declared], as each does in

     lib.clmi    module s : Shape;
                 module t : Shape;
     lib.clm     module s = a::lib::t;       where `a` includes `lib`
                 module t = a::lib::s; *)
let leads_back_to ~loaded ({ defined_as; _ } : Name_matching.definitions)
    ~declared ~implementation =
  let rec follow ~seen m =
    match m.bodies with
    | Of_file | Written_in _ | Module_body _ -> false
    | Instance { instance; _ } -> (
        match declared.bodies with
        | Instance { instance = first; _ } when Instance_id.equal instance first
          ->
            true
        | _ when Instance_id.Set.mem instance seen -> false
        | _ ->
            Instance_id.Map.find_opt instance defined_as.instances
            |> Option.exists (fun m ->
                follow
                  ~seen:(Instance_id.Set.add instance seen)
                  (Loaded.at m loaded)))
  in
  follow ~seen:Instance_id.Set.empty implementation

(* What is defined as itself where the file defines [name] as [implementation]:
   `t`, or a module that is declared in it, such as `t::inner`. *)
let find_defined_as_itself ~loaded definitions name ~declared ~implementation =
  pair_with ~loaded declared implementation
  |> List.find_opt (fun ({ declared; other; _ } : paired) ->
      leads_back_to ~loaded definitions ~declared ~implementation:other)
  |> Option.map (fun ({ path; declared; _ } : paired) ->
      (String.concat "::" (name :: path), declared))

(* The same for a functor in the module: `c::sorted`. A file can have a functor that
   leads back to itself where no module does:

     lib.clmi    module c : Collections;
     lib.clm     module own : Collections = a::lib::c;      where `a` includes `lib`
                 module c = own; *)
let find_functor_defined_as_itself ~loaded definitions name ~declared
    ~implementation =
  pair_with ~loaded declared implementation
  |> List.concat_map (paired_functors ~loaded)
  |> List.find_opt (fun ({ declared; other; _ } : paired_functor) ->
      is_defined_as definitions ~declared:declared.functor_ other.functor_)
  |> Option.map (fun ({ path; _ } : paired_functor) ->
      String.concat "::" (name :: path))

(* Later readings do not look at the definition of [name] again. *)
let remember_wrong name diagnostics st =
  {
    st with
    wrong_definitions =
      Names.add name (Confirmed diagnostics) st.wrong_definitions;
  }

(* In the `.clm`, the name is the module that it is defined as, and an alias of it
   in the interface is too:

     lib.clmi    module s : Shape;
                 module again = s;
     lib.clm     module s = shape;       `s` and `again` are `shape`

   After a mistake they stay what the interface declares, so that their uses are
   not reported too. *)
let define_module ({ name; awaited; span = _ } as definition) ~asked_by ~at
    entry st =
  let comparison =
    match (awaited.declared_as, entry, at) with
    | Known (Plain module_type), Known implementation, Some at ->
        Some
          {
            module_type;
            implementation;
            at;
            asked_by;
            defines = Some definition;
            before = [];
            around = None;
          }
    | _ -> None
  in
  let known_to_be_wrong, st = known_to_be_wrong name comparison st in
  let leave_wrong diagnostics =
    List.fold
      ~init:(leave_undefined name awaited ~found:(Some entry) st)
      (Fun.flip report) diagnostics
  in
  match (known_to_be_wrong, comparison) with
  | Some diagnostics, _ -> leave_wrong diagnostics
  | None, None -> leave_wrong []
  | None, Some ({ module_type = declared; implementation; at; _ } as comparison)
    -> (
      let loaded = st.loaded in
      let definitions =
        Name_matching.define ~loaded ~declared ~implementation st.definitions
      in
      let leave_defined_as_itself diagnostic =
        leave_wrong [ diagnostic ] |> remember_wrong name [ diagnostic ]
      in
      match
        ( find_defined_as_itself ~loaded definitions name ~declared
            ~implementation,
          find_functor_defined_as_itself ~loaded st.module_.defined_by_others
            name ~declared ~implementation )
      with
      | Some (_, declared), _
        when instance_id declared |> Option.exists (is_in_undefined_module st)
        ->
          leave_wrong []
      | Some (itself, _), _ ->
          leave_defined_as_itself (defined_as_itself itself at)
      | None, Some itself ->
          leave_defined_as_itself (functor_defined_as_itself itself at)
      | None, None -> (
          match
            Name_matching.mismatches ~loaded ~asked_by ~at ~definitions
              ~module_type:declared ~implementation
          with
          | [] ->
              let aliases =
                Names.map
                  (Instance.follow_alias definitions.defined_as)
                  awaited.aliases
              in
              { st with definitions }
              |> define_functors_in declared ~is_sealed:false ~implementation
                   ~at
              |> bind_awaited name
                   { declared_as = Known (Plain implementation); aliases }
              |> compare_again comparison
          | unmatched -> leave_wrong unmatched))

(* What declares the functor or the module that is defined in [st]. At the top of a
   file it is the interface. In the body of a module it is the module type of that,
   also if the module is declared in the interface. *)
let where_declared ~interface ~module_type ({ owner; _ } : state) : asked_by =
  match owner with
  | In_file [] -> interface
  | In_file (_ :: _)
  | Module _ | Module_type | Parameter _ | Functor _ | Application _ ->
      module_type

(* For a definition with no module type of its own, and then for one with it. *)
let functor_asked_by =
  where_declared ~interface:Functor_in_interface
    ~module_type:Functor_in_module_type

let module_type_asked_by =
  where_declared ~interface:Module_in_interface
    ~module_type:Module_in_module_type

type compared_parameters = {
  arguments : argument list;
      (** the parameters that are right, as far as names can say. The [given] of
          each is that of the interface. *)
  has_mismatch : bool;  (** which has been reported *)
}
(** The parameters of a functor that the interface declares, each with the one
    there. *)

(* Compares the parameter [taken] of a definition, whose name is [name], with
   [declared] in the interface. The ones before it can be named in both:

     coll.clmi   module set(ord : Ord, hash : HashOf<Key = ord::Key>) : S;
     coll.clm    module set(o : Any, h : HashOf<Key = o::Key>) { ... }

   The `ord` of the interface is an argument that is right for `o`. [around] is
   the application around the functor, if that is in a module that one makes. *)
let compare_parameter ?around ~asked_by ~name ~at ~declared ~taken
    { arguments; has_mismatch } st =
  let loaded = st.loaded in
  let definitions =
    Name_matching.with_modules_around around st.definitions
    |> with_arguments ~loaded arguments
  in
  match
    Name_matching.asked_for_more ~loaded ~definitions ~asked:taken ~declared
  with
  | Some difference ->
      ( { arguments; has_mismatch = true },
        report
          (parameter_asks_for_more ~declared_in:asked_by name difference at)
          st )
  | None ->
      let comparison =
        {
          module_type = taken;
          implementation = declared;
          at;
          asked_by;
          defines = None;
          before = arguments;
          around;
        }
      in
      let argument =
        Argument.make ~loaded ~parameter:taken ~given:declared ~at
      in
      ( { arguments = arguments @ [ argument ]; has_mismatch },
        compare_again comparison st )

(* [declared] are the parameters in the interface, and [taken] what the [params]
   of the definition are, one for each. *)
let compare_parameters ~asked_by ~name ~span params ~declared ~taken st =
  let wanted = Iarray.length declared and found = Iarray.length taken in
  if wanted = found then
    Iarray.combine declared taken
    |> Iarray.to_list |> List.combine params
    |> List.fold
         ~init:({ arguments = []; has_mismatch = false }, st)
         (fun (compared, st) (param, (declared, taken)) ->
           match
             ( declared,
               taken,
               declared_name (Functor_param.name param),
               Functor_param.module_type param
               |> Option.and_then module_type_span )
           with
           | ( Module_of { result = declared; _ },
               Module_of { result = taken; _ },
               Some (name, _),
               Some at ) ->
               compare_parameter ~asked_by ~name ~at ~declared ~taken compared
                 st
           | _ -> ({ compared with has_mismatch = true }, st))
  else
    ( { arguments = []; has_mismatch = true },
      (* The parser has reported a functor with no parameters. *)
      if found = 0 then st
      else
        report
          (wrong_number_of_parameters ~declared_in:asked_by name span
             ~declared:wanted ~found)
          st )

(* Compares the parameters of the functor [found] with those of [declared], which
   it defines. *)
let compare_parameters_of ~asked_by ~name ~(declared : applicable)
    ~(found : applicable) ~at st =
  let wanted = Iarray.length declared.takes
  and given = Iarray.length found.takes in
  if wanted <> given then
    ( { arguments = []; has_mismatch = true },
      report
        (wrong_number_of_parameters ~declared_in:asked_by name at
           ~declared:wanted ~found:given)
        st )
  else
    Iarray.combine declared.takes found.takes
    |> Iarray.fold_left
         (fun (compared, st) -> function
           | Module_of { result = declared; _ }, Module_of { result = taken; _ }
             ->
               compare_parameter ?around:found.around ~asked_by
                 ~name:(parameter_name taken) ~at ~declared ~taken compared st
           | Reported, _ | _, Reported ->
               ({ compared with has_mismatch = true }, st))
         ({ arguments = []; has_mismatch = false }, st)

let ascribe decl ~name ~at base implementation st =
  let owner = Symbol.Owner.inside st.owner name in
  match matched_instance base ~owner ~at implementation st with
  | None, st -> (Unknown, st)
  | Some result, st ->
      ( Known (Plain result),
        write_down decl
          (Ascribed
             {
               base;
               result;
               implementation = place ~loaded:st.loaded implementation;
               at;
             })
          st
        |> define_functors_in result ~is_sealed:true ~implementation ~at )

(* Defines the functor [declared] of the interface as [found]. It gives false if
   something is wrong with that, which has been reported. *)
let define_functor_of_interface ~name ~(declared : applicable)
    ~(found : applicable) ~at st =
  if
    is_defined_as st.module_.defined_by_others ~declared:declared.functor_
      found.functor_
  then (false, report (functor_defined_as_itself name at) st)
  else
    let asked_by = functor_asked_by st in
    match compare_parameters_of ~asked_by ~name ~declared ~found ~at st with
    | { has_mismatch = true; _ }, st -> (false, st)
    | { arguments; has_mismatch = false }, st ->
        let ({ definition = { shown; _ }; _ } as defined), st =
          definition_by_another
            { path = []; declared; other = found }
            ~is_sealed:false ~within:None ~at arguments st
        in
        let has_all, st =
          has_all_of declared.makes ~asked_by ~before:[] ~at shown st
        in
        ( has_all,
          if has_all then
            add_defined_by_another defined st
            |> define_functors_in declared.makes ~is_sealed:false
                 ~implementation:shown ~at
          else st )

(* Takes [entry], what the file declares for a functor of the interface. A functor
   with a body has been compared with that. From here on, the name and its aliases
   in the interface are what is defined here:

     coll.clmi   module cell(elem : Ord) : CellOf<Key = elem::Key>;
                 module pick = cell;
     coll.clm    module cell(elem : Ord) { ... }     `cell` and `pick` can be
                                                     applied *)
let define_functor { name; span; awaited } ~declared decl entry st =
  let leave_undefined = leave_undefined name awaited ~found:None in
  let bind st =
    let alias = place_entry ~loaded:st.loaded entry in
    let aliases = Names.map (fun _ -> alias) awaited.aliases in
    bind_awaited name { declared_as = entry; aliases } st
  in
  match (entry, Module_decl.form decl, st.owner) with
  | _, Some (Functor_with_body _), _ -> bind st
  | Known (Plain _), _, _ ->
      report (defined_as_module name span) st |> leave_undefined
  (* All that the body of a functor has is compared with the module type. *)
  | Known (Functor _), _, Functor _ -> bind st
  | ( Known (Functor found),
      form,
      (In_file _ | Module _ | Module_type | Parameter _ | Application _) ) -> (
      let at =
        match form with
        | Some (Module_bound expr) -> module_expr_span expr
        | Some
            ( Module_with_body _ | Functor_with_body _ | Functor_declared _
            | Module_declared )
        | None ->
            None
      in
      match
        define_functor_of_interface ~name ~declared ~found
          ~at:(Option.value at ~default:span)
          st
      with
      | true, st -> bind st
      | false, st -> leave_undefined st)
  | (Unknown | Unusable _), _, _ -> leave_undefined st

let write_down_definition
    { module_type; implementation; at; asked_by; defines; _ } st =
  match defines with
  | None -> st
  | Some { span; _ } ->
      write_down_at span
        (Defined
           {
             declared = module_type;
             implementation = place ~loaded:st.loaded implementation;
             at;
             asked_by;
           })
        st

type outcome = Right | Wrong of Diagnostic.t list | Depends_on_awaited

let compare_again_with ~loaded definitions
    { module_type; implementation; at; asked_by; defines = _; before; around } =
  let definitions =
    Name_matching.with_modules_around around definitions
    |> with_arguments ~loaded before
  in
  match
    Name_matching.mismatches ~loaded ~asked_by ~at ~definitions ~module_type
      ~implementation
  with
  | _ :: _ as unmatched -> Wrong unmatched
  | []
    when Name_matching.depends_on_awaited ~loaded ~at ~definitions ~module_type
           ~implementation ->
      Depends_on_awaited
  | [] -> Right

type suspect = {
  name : string;
  comparison : comparison;
  diagnostics : Diagnostic.t list;
}

(* The definitions to report first of the [suspects], which are all those that are
   wrong as the file is. One can be wrong only because of another:

     lib.clmi    module t : Shape;
                 module s : { module inner = t; };
                 module b : { module mid = s; };
     lib.clm     module b = good;        its `mid` has `shape` as its `inner`
                 module s = bad;         its `inner` is not `shape`
                 module t = shape;

   `b` and `s` are suspects. If nothing was known of `s`, then `b` could be right.
   But `s` is wrong also if nothing is known of `b`, so it is a culprit. All that
   are wrong like that are culprits, as none is wrong because of another.

   If there is none, each could be right if another was not wrong. Then one is
   taken. *)
let culprits ~loaded definitions suspects =
  let nothing_known =
    List.fold ~init:definitions
      (fun definitions { comparison = { module_type; _ }; _ } ->
        Name_matching.await ~loaded module_type definitions)
      suspects
  in
  let is_wrong_alone { comparison; _ } =
    let { module_type; implementation; _ } = comparison in
    let definitions =
      Name_matching.define ~loaded ~declared:module_type ~implementation
        nothing_known
    in
    match compare_again_with ~loaded definitions comparison with
    | Wrong _ -> true
    | Right | Depends_on_awaited -> false
  in
  match List.filter is_wrong_alone suspects with
  | _ :: _ as wrong_alone -> wrong_alone
  | [] -> List.take 1 suspects

type compared =
  | All_right of state
  | Found_wrong of wrong_definitions
      (** these, and those that were found before *)

(* Makes each comparison again, now that the file has defined all that it will:

     lib.clmi    module s : Shape;
                 module b : { module inner = s; };
     lib.clm     module b = user;        its `inner` has to be `shape`
                 module s = shape;

   If the definition of `s` is wrong or missing, nobody can say whether `b` is
   right. That is the one error, and `b` is taken for wrong too, with nothing to
   report.

   A comparison that defines nothing, as for `module local : Has = user;`, is only
   looked at once every definition is right. No other depends on it, so all of
   these that are wrong are reported at once. *)
let compare_with_definitions st =
  let compared =
    List.rev_map
      (fun comparison ->
        ( comparison,
          compare_again_with ~loaded:st.loaded st.definitions comparison ))
      st.comparisons
  in
  let suspect (({ defines; _ } as comparison), outcome) =
    match (defines, outcome) with
    | Some ({ name; _ } : definition), Wrong diagnostics ->
        Some { name; comparison; diagnostics }
    | Some _, (Right | Depends_on_awaited) | None, _ -> None
  in
  let undecided (({ defines; _ } as comparison), outcome) =
    match outcome with
    | Depends_on_awaited ->
        Option.map
          (fun ({ name; _ } : definition) ->
            { name; comparison; diagnostics = [] })
          defines
    | Right | Wrong _ -> None
  in
  match
    ( culprits ~loaded:st.loaded st.definitions
        (List.filter_map suspect compared),
      List.filter_map undecided compared )
  with
  | (_ :: _ as wrong), _ | [], (_ :: _ as wrong) ->
      Found_wrong
        (List.fold ~init:st.wrong_definitions
           (fun found ({ name; comparison; diagnostics } : suspect) ->
             Names.add name (Found_once { comparison; diagnostics }) found)
           wrong)
  | [], [] ->
      let finish st (comparison, outcome) =
        match outcome with
        | Right ->
            { st with comparisons = comparison :: st.comparisons }
            |> write_down_definition comparison
        | Wrong diagnostics -> List.fold ~init:st (Fun.flip report) diagnostics
        | Depends_on_awaited -> st
      in
      All_right (List.fold ~init:{ st with comparisons = [] } finish compared)

(* Whether the definition of [name] is known to be right with all others as they
   are now. *)
let is_right_now name ({ module_type; implementation; _ } as comparison)
    { loaded; definitions; _ } =
  let definitions =
    Name_matching.define ~loaded ~declared:module_type ~implementation
      definitions
  in
  match
    find_defined_as_itself ~loaded definitions name ~declared:module_type
      ~implementation
  with
  | Some _ -> false
  | None -> (
      match compare_again_with ~loaded definitions comparison with
      | Right -> true
      | Wrong _ | Depends_on_awaited -> false)

type found_again =
  | All_confirmed of state
  | Some_right of wrong_definitions  (** without those that are right now *)

(* Looks at those that this reading has [Found_again]. What one is compared with
   can be another module than in the last reading:

     lib.clmi    module t : Shape;
                 module u : Shape;
                 module s : { module inner = t; };
                 module q : { module inner = u; };
     lib.clm     module s = other;       wrong
                 module q = users;       its `inner` is `shape`
                 module u = s::inner;    was the one of `other`, and is `t` now
                 module t = shape;

   `q` was wrong only because of `s`, and is right now. The first in the file
   stays wrong in any case, so that the readings come to an end. *)
let look_at_found_again st =
  let found_again =
    Names.bindings st.wrong_definitions
    |> List.filter_map (fun (name, wrong_definition) ->
        match wrong_definition with
        | Found_again wrong -> Some (name, wrong)
        | Confirmed _ -> None
        | Found_once _ -> failwith "a wrong definition that was not looked at")
    |> List.sort (fun (_, (a : wrong)) (_, (b : wrong)) ->
        Source.Offset.compare a.comparison.at.start b.comparison.at.start)
  in
  let is_right (name, ({ comparison; _ } : wrong)) =
    is_right_now name comparison st
  in
  let right =
    match found_again with
    | [] -> []
    | _ :: others -> List.filter is_right others
  in
  let confirm definitions (name, ({ diagnostics; _ } : wrong)) =
    Names.add name (Confirmed diagnostics) definitions
  in
  let wrong_definitions =
    List.fold ~init:st.wrong_definitions confirm found_again
  in
  match right with
  | [] -> All_confirmed { st with wrong_definitions }
  | _ :: _ ->
      Some_right
        (List.fold ~init:wrong_definitions
           (fun definitions (name, _) -> Names.remove name definitions)
           right)

(* Reads a file, or the body of a functor, as often as it takes to know which of
   its definitions are wrong:

     lib.clmi    module t : Shape;
                 module s : { module inner = t; };
     lib.clm     module s = users;       its `inner` is not `shape`
                 module local = s;
                 module t = shape;

   That `s` is wrong is only known at the end, and by then `local` is `users`. So
   `local::inner` and `s::inner` would be two modules, and their types would not
   fit. In the second reading `s` is what the interface declares from the start,
   and so `local` is too.

   A reading finds all that are wrong whatever the others are. One of them can be
   the same module as another, as after `module s2 = s;` in the file above. So the
   next reading keeps it as wrong only if it finds the same module for it, which
   is still wrong at the end of that reading ([look_at_found_again]). Otherwise the
   one after looks at it as if nothing was known of it.

   This ends, as there are more [Confirmed] definitions after each reading that
   is given some that were [Found_once], and none is ever taken out again:

   - What a definition names is found by what is above it. A path sees only that,
     and in `a::lib::t`, through a file that includes the interface, `t` is what
     the interface declares, whether the file defines it above, below or not at
     all. So it is one module in all readings.
   - What is above the first of those that were [Found_once] is read as it was
     before, so that one is the same module again and is confirmed.
   - There are only as many as the interface declares.
   - A reading that is given none is the last, or gives some to the next one.

   So the number of readings follows how many depend on each other in a row, and
   not how many are wrong.

   What is not known can hide the mistake that it is not known because of:

     lib.clmi    module u : Shape;
                 module s : { module inner = u; };
     lib.clm     module s = wrap(shape);
                 module u = wrap(s);         `s` is no `Shape`

   There is no `u` after that mistake, so nobody knows whether `s` is right. In the
   second reading nothing is known of `s`, and `wrap(s)` could be right. So if the
   last reading finds nothing to report, what an earlier one has found is. *)
let read_until_right read =
  let count_confirmed definitions =
    Names.fold
      (fun _ definition count ->
        match definition with
        | Confirmed _ -> count + 1
        | Found_once _ | Found_again _ -> count)
      definitions 0
  in
  let check_progress ~given ~after =
    let is_found_once _ = function
      | Found_once _ -> true
      | Found_again _ | Confirmed _ -> false
    in
    if
      Names.exists is_found_once given
      && count_confirmed after <= count_confirmed given
    then failwith "a reading that confirms no definition as wrong"
  in
  let rec with_ given ~reported =
    let st : state = read given in
    let reported =
      match st.diagnostics with [] -> reported | _ :: _ as found -> found
    in
    match look_at_found_again st with
    | Some_right after ->
        check_progress ~given ~after;
        with_ after ~reported
    | All_confirmed st -> (
        check_progress ~given ~after:st.wrong_definitions;
        match (compare_with_definitions st, reported) with
        | Found_wrong wrong_definitions, _ -> with_ wrong_definitions ~reported
        | All_right ({ diagnostics = []; _ } as st), _ :: _
          when not (Names.is_empty st.wrong_definitions) ->
            { st with diagnostics = reported }
        | All_right st, _ -> st)
  in
  with_ Names.empty ~reported:[]

let completeness_of_module entry decl =
  match (entry, Module_decl.form decl) with
  | Known (Plain _), Some Module_declared
  | Known (Functor _), Some (Functor_declared _) ->
      Needs_definition
  | (Known (Plain _ | Functor _) | Unknown | Unusable _), _ -> Defined

let awaited_definition decl st =
  declared_name (Module_decl.name decl)
  |> Option.and_then (fun (name, span) ->
      Names.find_opt name st.awaited_modules
      |> Option.map (fun awaited -> { name; span; awaited }))

(* Where the module type is that the body in [decl] is compared with. *)
let ascription_span decl =
  Module_decl.ascription decl
  |> Option.and_then Module_ascription.module_type
  |> Option.and_then module_type_span

let define_awaited_module ({ name; span; _ } as definition) decl entry st =
  let own_module_type = ascription_span decl in
  let asked_by =
    match own_module_type with
    | None -> Given_module_type
    | Some _ -> module_type_asked_by st
  in
  let define = define_module definition ~asked_by in
  match (entry, Module_decl.form decl) with
  | _, Some (Module_bound expr) ->
      let entry, st = without_functor expr (entry, st) in
      let at =
        match own_module_type with
        | Some _ as at -> at
        | None -> module_expr_span expr
      in
      define ~at entry st
  | Known (Plain body), Some (Module_with_body _) ->
      let at = Option.value own_module_type ~default:span in
      define ~at:(Some at) (Known body) st
  | Known (Functor _), _ ->
      st |> report (functor_not_applied name span) |> define ~at:None Unknown
  | Known (Plain _), _ -> failwith "a module that is bound to nothing"
  | (Unknown | Unusable _), _ -> define ~at:None Unknown st

let add_or_define_module decl entry ~naming st =
  let deprecated = Attributes.deprecated (Module_decl.attributes decl) in
  match awaited_definition decl st with
  | Some ({ name; span; awaited } as definition) ->
      let st =
        {
          st with
          awaited_modules = Names.remove name st.awaited_modules;
          declared_modules = Names.add name span st.declared_modules;
        }
      in
      let st =
        match awaited.declared_as with
        | Known (Functor declared) ->
            define_functor definition ~declared decl entry st
        | Known (Plain _) | Unknown | Unusable _ ->
            define_awaited_module definition decl entry st
      in
      let earlier = deprecated_module name st.module_ in
      st
      |> deprecated_agrees_with_interface name span ~earlier ~later:deprecated
      |> note_definition_name ~naming name span awaited.declared_as
  | None ->
      let completeness = completeness_of_module entry decl in
      add_module (Module_decl.name decl) entry ~completeness ~naming ~deprecated
        st

(* Whether [decl], with its [ascription] and [form], read into [st], makes the
   module that its name stands for, or gives another name to one:
   `module c = b;` and [module shape = #include "shape";] do, but not
   [module own = elem;] for a parameter `elem`, which is a module of its own
   ([Named_parameter]). *)
let module_naming decl ~ascription ~form st =
  match (ascription, form) with
  | None, Some (Module_bound (Me_macro _)) -> Alias
  | None, Some (Module_bound (Me_path _)) -> (
      match written_module_with_type ~loaded:st.loaded decl st.module_ with
      | Some (Named_parameter _) -> Made_here
      | Some (Ascribed _ | Declared _) | None -> Alias)
  | ( _,
      Some
        ( Module_bound (Me_apply _ | Me_switch _ | Me_error _)
        | Module_with_body _ | Functor_with_body _ | Functor_declared _
        | Module_declared ) )
  | Some _, Some (Module_bound (Me_path _ | Me_macro _))
  | _, None ->
      Made_here

(* Whether a module type [node] is another name for one, as `Ord` in
   `module type Again = Ord;` is. *)
let module_type_naming : module_type option -> naming = function
  | Some (Mt_path _) -> Alias
  | Some (Mt_body _ | Mt_with _ | Mt_error _) | None -> Made_here

let start ?outer ~loaded ~container ~owner ~origin ~first_named ~definitions
    module_ =
  {
    module_;
    loaded;
    container;
    owner;
    origin;
    declared = Names.empty;
    declared_modules = Names.empty;
    declared_module_types = Names.empty;
    interface_modules = Names.empty;
    awaited_modules = Names.empty;
    definitions;
    comparisons = [];
    wrong_definitions = Names.empty;
    first_named;
    outer;
    noted_names = [];
    diagnostics = [];
  }

type read_body = {
  body : t;
  shown : t option;
      (** what is seen from outside: what an application declares. It is [None]
          if that is not known, as the module type has a mistake or the body has
          not all of it. *)
  ascription : ascription option;
}

(* A module type, the parameters of a functor and the body of one are read as a
   file is, with what is [around] them. What is in them has symbols of the file,
   and none that another has: the numbering goes on from the file's, and the
   file's goes on from there.

     [inside]       a new module, with the file around it
     [inside_body]  the same, for a body that belongs to [owner]. If that has
                    the path of a module in it, this is the body of the module
     [after]        the file again, once [inner] has been read
     [contents]     what was read, without a link to the file. [Interface] puts
                    it back with [within] *)

let braces span st =
  { module_id = st.module_.id; origin = st.origin; span; inherited = None }

let inside span st =
  let { id; next_index; written; defined_by_others; _ } = st.module_ in
  {
    (empty id) with
    first_index = next_index;
    next_index;
    written;
    defined_by_others;
    bodies = Written_in (braces span st);
    around = Some st.module_;
  }

let inside_body ~(owner : Symbol.Owner.t) span st =
  let ({ id; next_index; _ } as contents) = inside span st in
  match owner with
  | Functor { path = []; _ } -> contents
  | In_file (_ :: _) | Functor { path = _ :: _; _ } ->
      let instance = Instance_id.make id ~index:next_index in
      {
        contents with
        next_index = next_index + 1;
        bodies = Module_body { instance; owner; braces = braces span st };
      }
  | In_file [] | Module _ | Module_type | Parameter _ | Application _ ->
      failwith "a body in braces that is of neither a module nor a functor"

let after inner st =
  let { next_index; written; defined_by_others; _ } = inner.module_ in
  {
    st with
    module_ = { st.module_ with next_index; written; defined_by_others };
    loaded = inner.loaded;
    (* The comparisons are made again at the end of the file. *)
    definitions = inner.definitions;
    (* The names that they define are those of [inner], which has written that
       down, and the file can have modules of the same names. *)
    comparisons =
      List.map
        (fun comparison -> { comparison with defines = None })
        inner.comparisons
      @ st.comparisons;
    noted_names = List.rev_append inner.noted_names st.noted_names;
    diagnostics = inner.diagnostics @ st.diagnostics;
  }

let contents inner =
  {
    inner.module_ with
    around = None;
    written = Source.Offset.Map.empty;
    defined_by_others = Functor_map.empty;
  }

(* A function declared without a body is completed by its definition in
   whichever order the two come. *)
let definitions_owed st =
  let st =
    Names.fold
      (fun name ({ declared_as; _ } as awaited) st ->
        let diagnostic =
          match declared_as with
          | Known (Functor _) -> functor_not_defined name
          | Known (Plain _) | Unknown | Unusable _ -> module_not_defined name
        in
        report diagnostic st |> leave_undefined name awaited ~found:None)
      st.awaited_modules st
  in
  Names.fold
    (fun name (entry : entity entry) st ->
      match entry with
      | Known { kind; completeness = Needs_definition; _ } -> (
          match Names.find_opt name st.declared with
          | None -> report (interface_not_satisfied name kind) st
          | Some { span; _ } -> report (never_defined name span) st)
      | Known { completeness = Defined | Extern; _ } | Unknown | Unusable _ ->
          st)
    st.module_.entities st

(* The modules and functors that [declared_in] only declares, each with its
   aliases. It is an interface or a module type. *)
let awaited_modules ~loaded declared_in =
  let is_declared name _ = String.Set.mem name declared_in.undefined_modules in
  let declared, bound = Names.partition is_declared declared_in.modules in
  let names_of_instances =
    Names.fold
      (fun name entry names ->
        match entry_at ~loaded entry with
        | Known (Plain module_) ->
            pair_with ~loaded module_ module_
            |> List.fold ~init:names (fun names ({ declared; _ } : paired) ->
                match declared.bodies with
                | Instance { instance; _ } ->
                    Instance_id.Map.add instance name names
                | Of_file | Written_in _ | Module_body _ -> names)
        | Known (Functor _) | Unknown | Unusable _ -> names)
      declared Instance_id.Map.empty
  in
  let names_of_functors =
    let add_functors_in name module_ names =
      pair_with ~loaded module_ module_
      |> List.concat_map (paired_functors ~loaded)
      |> List.fold ~init:names (fun names ({ declared; _ } : paired_functor) ->
          Functor_map.add declared.functor_ name names)
    in
    Names.fold
      (fun name entry names ->
        match entry_at ~loaded entry with
        | Known (Functor { functor_; _ }) -> Functor_map.add functor_ name names
        | Known (Plain module_) -> add_functors_in name module_ names
        | Unknown | Unusable _ -> names)
      declared Functor_map.empty
  in
  let alias_of = function
    | Known (Here (Plain { bodies = Instance { instance; _ }; _ })) ->
        Instance_id.Map.find_opt instance names_of_instances
    | Known (Here (Functor { functor_; _ })) ->
        Functor_map.find_opt functor_ names_of_functors
    | Known (File _ | Headers _ | Here (Plain _)) | Unknown | Unusable _ -> None
  in
  let add_alias alias entry awaited =
    match alias_of entry with
    | None -> awaited
    | Some name ->
        Names.update name
          (Option.map (fun ({ aliases; _ } as module_) ->
               { module_ with aliases = Names.add alias entry aliases }))
          awaited
  in
  Names.map
    (fun entry ->
      { declared_as = entry_at ~loaded entry; aliases = Names.empty })
    declared
  |> Names.fold add_alias bound

(* The modules of [declared_in] have their names from the start, but for those that
   it only declares, and their aliases: what is read next defines them. *)
let with_modules_of declared_in st =
  let awaited_modules = awaited_modules ~loaded:st.loaded declared_in in
  let first_named =
    Names.fold
      (fun name { aliases; _ } ->
        First_named.with_aliases_of name
          (List.map (fun (alias, _) -> alias) (Names.bindings aliases)))
      awaited_modules st.first_named
  in
  let is_awaited =
    Names.fold
      (fun name { aliases; _ } names ->
        Names.fold (fun alias _ -> String.Set.add alias) aliases names
        |> String.Set.add name)
      awaited_modules String.Set.empty
  in
  let definitions =
    Names.fold
      (fun _ { declared_as; _ } definitions ->
        match declared_as with
        | Known (Plain declared) ->
            Name_matching.await ~loaded:st.loaded declared definitions
        | Known (Functor _) | Unknown | Unusable _ -> definitions)
      awaited_modules st.definitions
  in
  let modules =
    Names.filter
      (fun name _ -> not (String.Set.mem name is_awaited))
      declared_in.modules
  in
  {
    st with
    module_ = { st.module_ with modules; undefined_modules = String.Set.empty };
    interface_modules = declared_in.modules;
    awaited_modules;
    first_named;
    definitions;
  }

(* What the body of a functor has from the start, as the module type of the
   functor defines it:

     module type CellOf {
         type Key;                                the body defines it
         type Pair = struct { Key* a; Key* b; };  inherited
         int count(Pair* pair);                   the body defines it
     }

   A type that is given in `CellOf<Key = int>` is for the body to define too. *)
let inherit_from inherited st =
  let is_inherited name = function
    | Known { kind = Type; completeness; _ } ->
        completeness = Defined
        && not (String.Set.mem name inherited.given_types)
    | Known { kind = Constant; _ } | Unknown | Unusable _ -> true
    | Known { kind = Function | Variable; _ } -> false
  in
  let with_inherited braces =
    { braces with inherited = instance_id inherited }
  in
  let bodies =
    match st.module_.bodies with
    | Written_in braces -> Written_in (with_inherited braces)
    | Module_body ({ braces; _ } as body) ->
        Module_body { body with braces = with_inherited braces }
    | (Of_file | Instance _) as bodies -> bodies
  in
  let entities = Names.filter is_inherited inherited.entities in
  let module_types = inherited.module_types in
  { st with module_ = { st.module_ with entities; module_types; bodies } }
  |> with_modules_of inherited

(* A module that the body of a functor does not define is missing, which is reported
   where the module type is. An alias of it in the module type is not missing too. *)
let give_up_awaited st =
  Names.fold
    (fun _ { aliases; _ } -> bind_unknown_modules aliases)
    st.awaited_modules
    { st with awaited_modules = Names.empty }

(* The body of a functor, where each name that should be defined and is not, as is
   reported, has become unknown. So a use of it is no second mistake:

     module cell(order : Ord) : S {       `S` has `type T;` and `module order : Ord;`
         type T;                          `T` is unknown
         order::Key* first;               so is `order`, and not the parameter
     } *)
let without_undefined ?inherited body =
  let or_unknown declared defined =
    Names.union
      (fun _ _ entry -> Some entry)
      (Names.map (fun _ -> Unknown) declared)
      defined
  in
  let entities =
    Names.map
      (function
        | Known { kind = Type; completeness = Needs_definition; _ } -> Unknown
        | (Known _ | Unknown | Unusable _) as entry -> entry)
      body.entities
  in
  match inherited with
  | None -> { body with entities }
  | Some { entities = declared; modules; _ } ->
      {
        body with
        entities = or_unknown declared entities;
        modules = or_unknown modules body.modules;
      }

(* What the body inherits from the interface names the parameters of that. So each
   `elem` of the interface is an argument, and `e` is what it becomes. *)
let as_parameters_of_definition ~loaded =
  List.map (fun { parameter; given; at; _ } ->
      Argument.make ~loaded ~parameter:(Loaded.at given loaded) ~given:parameter
        ~at)

(* The modules that what has the owner is in, up to the file, the functor or the
   module type. *)
let modules_in_body : Symbol.Owner.t -> string list = function
  | In_file modules | Functor { path = modules; _ } -> modules
  | Module_type -> []
  | Module _ | Parameter _ | Application _ ->
      failwith "a functor that is written in a module with a module type"

let functor_id st ~(whole : Source.Span.t) name : Symbol.Application.functor_ =
  {
    module_id = st.module_.id;
    place = Written_at { origin = st.origin; start = whole.start };
    name;
    in_modules = modules_in_body st.owner;
    written_in =
      Option.fold (functor_around st) ~none:Symbol.Application.File_top
        ~some:(fun functor_ -> Symbol.Application.Body_of functor_);
  }

let functor_defined_in_module_type decl body st =
  match (declared_name (Module_decl.name decl), span body) with
  | Some (name, _), Some span ->
      report (functor_body_in_module_type name span) st
  | None, _ | _, None -> st

(* Goes through the declarations of a file, a module type or the body of a functor
   twice:

     type Point = shape::Point;              first        Point#0
     module shape = #include "shape";        second       shape
     using shape::area;                      second       area, from shape
     int twice(Point p) {                    first        twice#1
         return 2 * area(p);
     }

   The first time is for functions, variables and types, whose order does not
   matter. The second is for modules, module types and [using]s, which are read
   in order, each with those above it. The rest has been read by then, as a
   [using] can clash with any of it. *)
let rec declarations include_ ~loaded ~container ~(owner : Symbol.Owner.t)
    ~origin ~first_named ~definitions module_ decls =
  start ~loaded ~container ~owner ~origin ~first_named ~definitions module_
  |> read include_ decls

and read include_ decls st =
  let st = List.fold ~init:st declaration decls in
  List.fold ~init:st (in_order include_) decls

and in_order include_ st = function
  | Decl_module decl ->
      let ascription = Module_decl.ascription decl in
      let form = Module_decl.form decl in
      let entry, st = module_ include_ decl ~ascription ~form st in
      add_or_define_module decl entry
        ~naming:(module_naming decl ~ascription ~form st)
        st
  | Decl_module_type decl ->
      let node = Module_type_decl.module_type decl in
      let entry, st = module_type include_ node st in
      add_module_type
        (Module_type_decl.name decl)
        entry ~naming:(module_type_naming node)
        ~deprecated:(Attributes.deprecated (Module_type_decl.attributes decl))
        st
  | Decl_using decl -> use decl st
  | Decl_fn _ | Decl_var _ | Decl_type _ | Decl_static_assert _ | Decl_macro _
  | Decl_attr _ | Decl_error _ ->
      st

and module_ include_ decl ~ascription ~form st =
  match (ascription, form) with
  | ascription, Some (Module_with_body body) ->
      module_with_body include_ decl ~ascription body st
  | ascription, Some (Functor_declared params) -> (
      match (st.container, declared_name (Module_decl.name decl)) with
      | Implementation, Some (name, span) ->
          (Unknown, report (functor_declared_here name span) st)
      | (Interface | Module_type), Some (name, _) ->
          functor_without_body include_ decl ~name ~params ~ascription st
      | (Interface | Implementation | Module_type), None -> (Unknown, st))
  | ascription, Some (Functor_with_body { params; body }) -> (
      match (st.container, st.owner, awaited_definition decl st) with
      | Module_type, _, _ ->
          (Unknown, functor_defined_in_module_type decl body st)
      | Interface, _, _ ->
          ( Unknown,
            Option.fold ~none:st
              ~some:(fun span -> report (functor_body_in_interface span) st)
              (span body) )
      | ( Implementation,
          (Parameter _ | Module _ | Module_type | Application _),
          _ ) ->
          failwith "a functor that is written in a module with a module type"
      | ( Implementation,
          In_file _,
          Some
            ({ awaited = { declared_as = Known (Functor declared); _ }; _ } as
             definition) ) ->
          functor_of_interface include_ decl definition declared ~params
            ~ascription ~body st
      | Implementation, (In_file _ | Functor _), (Some _ | None) -> (
          match declared_name (Module_decl.name decl) with
          | Some (name, _) ->
              functor_ include_ decl ~name ~params ~ascription ~body st
          | None -> (Unknown, st)))
  | Some ascription, Some (Module_bound expr) ->
      let base, st =
        module_type include_ (Module_ascription.module_type ascription) st
      in
      let implementation, st =
        bound include_ decl expr st |> without_functor expr
      in
      ascribed decl expr base implementation st
  | None, Some (Module_bound (Me_path node as expr)) ->
      let declared = bound include_ decl expr st in
      Me_path.path node
      |> Option.fold ~none:declared ~some:(fun path ->
          bound_to_path decl path declared)
  | None, Some (Module_bound expr) -> bound include_ decl expr st
  | Some ascription, Some Module_declared -> (
      let base, st =
        module_type include_ (Module_ascription.module_type ascription) st
      in
      match (base, declared_name (Module_decl.name decl)) with
      | Known base, Some (name, span) -> declare_module decl ~name ~span base st
      | _ -> (Unknown, st))
  | None, Some Module_declared | _, None -> (Unknown, st)

and module_with_body include_ decl ~ascription body st =
  match
    ( st.container,
      ascription,
      declared_name (Module_decl.name decl),
      span body,
      awaited_definition decl st )
  with
  | Interface, _, Some (name, _), Some span, _ ->
      (Unknown, report (module_body_in_interface name span) st)
  | Module_type, _, Some (name, _), Some span, _ ->
      (Unknown, report (module_body_in_module_type name span) st)
  | Implementation, _, Some (name, name_span), Some span, awaited ->
      let owner = Symbol.Owner.with_body st.owner name in
      let { body = contents; shown; ascription }, st =
        match (ascription, awaited) with
        | ( None,
            Some { awaited = { declared_as = Known (Plain declared); _ }; _ } )
          ->
            body_of_declared include_ ~owner ~at:name_span ~span body ~declared
              st
        | Some _, _
        | ( None,
            ( None
            | Some
                {
                  awaited =
                    {
                      declared_as = Known (Functor _) | Unknown | Unusable _;
                      _;
                    };
                  _;
                } ) ) ->
            read_body include_ ~owner ~ascription ~span body st
      in
      ( Option.fold shown ~none:Unknown ~some:(fun shown -> Known (Plain shown)),
        write_down decl (Module_header { contents; ascription }) st )
  | _, _, None, _, _ | _, _, _, None, _ -> (Unknown, st)

and ascribed decl expr base implementation st =
  match
    ( base,
      implementation,
      declared_name (Module_decl.name decl),
      module_expr_span expr )
  with
  | Known base, Known implementation, Some (name, _), Some at ->
      ascribe decl ~name ~at base implementation st
  | _ -> (Unknown, st)

and module_type include_ node st =
  match node with
  | None | Some (Mt_error _) -> (Unknown, st)
  | Some (Mt_path node) -> named_module_type (Mt_path.path node) st
  | Some (Mt_with node) -> refined node st
  | Some (Mt_body node) ->
      span node
      |> Option.fold ~none:(Unknown, st)
           ~some:(module_type_body include_ node st)

and module_type_body include_ node st span =
  let inner =
    declarations_inside include_ ~container:Module_type ~owner:Module_type span
      (Mt_body.decls node) st
  in
  let contents = contents inner in
  (Known contents, after inner st |> write_down node (Body contents))

and declarations_inside include_ ~container ~(owner : Symbol.Owner.t) span decls
    st =
  let first_named =
    First_named.within ~around:st.first_named
      (First_named.of_declarations decls)
  in
  declarations include_ ~loaded:st.loaded ~container ~owner ~origin:st.origin
    ~first_named ~definitions:st.definitions (inside span st) decls

(* The parameters are a module of their own, between the file and the body:

     module cell(elem : Ord) {        file         Ord
         type Cell = elem::Key*;        parameters   elem, an instance of Ord
     }                                    body         Cell

   So the body can use `elem`, and it is not among what `cell` declares. *)
and functor_ include_ decl ~name ~params ~ascription ~body st =
  match (span decl, span body) with
  | Some whole, Some span ->
      let functor_ = functor_id st ~whole name in
      let parameters, takes = parameters include_ functor_ ~whole st params in
      let { body; shown; ascription }, after_body =
        read_body include_
          ~owner:(owner_in_functor functor_)
          ~ascription ~span body parameters
      in
      let written =
        Functor_header
          {
            functor_id = functor_;
            parameters = contents parameters;
            contents = Some body;
            ascription;
            defines = None;
            given_functors = [];
          }
      in
      ( Option.fold ~none:Unknown
          ~some:(fun makes ->
            Known (Functor { functor_; takes; makes; around = None }))
          shown,
        after after_body st |> write_down decl written )
  | _ -> (Unknown, st)

(* `module cell(elem : Ord) : CellOf<Key = elem::Key>;` in an interface. *)
and functor_without_body include_ decl ~name ~params ~ascription st =
  match (span decl, Option.bind ascription Module_ascription.module_type) with
  | Some whole, Some module_type_node -> (
      let functor_ = functor_id st ~whole name in
      let parameters, takes = parameters include_ functor_ ~whole st params in
      match
        ( module_type include_ (Some module_type_node) parameters,
          module_type_span module_type_node )
      with
      | (Known base, inner), Some at ->
          let makes, inner =
            instantiate base ~owner:(owner_in_functor functor_) inner
          in
          let written =
            Functor_header
              {
                functor_id = functor_;
                parameters = contents parameters;
                contents = None;
                ascription = Some (Without_body { base; result = makes; at });
                defines = None;
                given_functors = [];
              }
          in
          ( Known (Functor { functor_; takes; makes; around = None }),
            after inner st |> write_down decl written )
      | (_, inner), _ -> (Unknown, after inner st))
  | _ -> (Unknown, st)

(* The definition of a functor that the interface declares. It is a functor of its
   own, with its own parameters, and it is compared with the one of the interface
   as if it was applied to the parameters there:

     coll.clmi   module cell(elem : Ord) : CellOf<Key = elem::Key>;
     coll.clm    module cell(e : HasKey) {       `elem` has all that `e` asks for
                     type Key = e::Key;          `cell(elem)::Key` is `elem::Key`
                     type Cell = struct { int n; };
                     int checks = 0;
                 }

   Those who apply it in this file see what the definition shows, here with
   `checks` and the struct. All others see the `CellOf` of the interface. It is one
   functor for all of them, so it has one id.

   If it is not right, which is reported, it is what the interface says in this
   file too. *)
and functor_of_interface include_ decl { name; span = name_span; _ }
    ({ functor_; makes = declared; takes = declared_parameters; around = _ } as
     applicable) ~params ~ascription ~body st =
  match (span decl, span body) with
  | Some whole, Some span ->
      let parameters, takes = parameters include_ functor_ ~whole st params in
      let { arguments; has_mismatch }, parameters =
        compare_parameters ~asked_by:(functor_asked_by st) ~name ~span:name_span
          params ~declared:declared_parameters ~taken:takes parameters
      in
      let owner = owner_in_functor functor_ in
      let made, inner =
        match ascription with
        | Some _ -> read_body include_ ~owner ~ascription ~span body parameters
        | None ->
            body_from_interface include_ ~owner ~at:name_span ~span body
              ~declared ~arguments parameters
      in
      let at, asked_by =
        match ascription_span decl with
        | Some at -> (at, module_type_asked_by st)
        | None -> (name_span, functor_asked_by st)
      in
      let shown, inner =
        match made.shown with
        | Some shown when not has_mismatch ->
            let has_all, inner =
              has_all_of declared ~asked_by ~before:arguments ~at shown inner
            in
            ((if has_all then Some shown else None), inner)
        | Some _ | None -> (None, inner)
      in
      let defines, (given_functors, inner) =
        match shown with
        | None -> (None, ([], inner))
        | Some shown ->
            ( Some { arguments; declared; shown; at },
              define_functors_in declared ~is_sealed:false ~implementation:shown
                ~at inner
              |> functors_given arguments )
      in
      let written =
        Functor_header
          {
            functor_id = functor_;
            parameters = contents parameters;
            contents = Some made.body;
            ascription = made.ascription;
            defines;
            given_functors;
          }
      in
      let applicable =
        Option.fold ~none:applicable
          ~some:(fun makes -> { functor_; takes; makes; around = None })
          shown
      in
      (Known (Functor applicable), after inner st |> write_down decl written)
  | _ -> (Unknown, st)

(* What the body of a module declares that only something else gives a module type,
   as `module counter : S;` in the interface or in the module type of the module
   around it does. That is [declared]. *)
and body_of_declared include_ ~owner ~at ~span body ~declared st =
  let inherited, body, st =
    inheriting_body include_ ~owner ~span body declared st
  in
  ( {
      body = without_undefined ~inherited body;
      shown = Some body;
      ascription = Some (Of_declaration { declared; inherited; at });
    },
    st )

(* What the body of a functor declares that has no module type but the one in the
   interface, which is [declared]. *)
and body_from_interface include_ ~owner ~at ~span body ~declared ~arguments st =
  let arguments = as_parameters_of_definition ~loaded:st.loaded arguments in
  let inherited, body, inner =
    inheriting_body ~arguments include_ ~owner ~span body declared st
  in
  ( {
      body = without_undefined ~inherited body;
      shown = Some body;
      ascription = Some (Of_interface { declared; inherited; arguments; at });
    },
    inner )

(* What a [body] with the module type [base] declares: the instance of [base] that
   it starts from, and all that it has. [arguments] is for a [base] that names
   other parameters than the body. *)
and inheriting_body ?arguments include_ ~owner ~span body base st =
  let inherited, st = instantiate ?arguments base ~owner st in
  let read wrong_definitions =
    let first st = inherit_from inherited { st with wrong_definitions } in
    body_declarations include_ ~owner ~span ~first body st
  in
  let inner = read_until_right read |> give_up_awaited |> definitions_owed in
  (inherited, contents inner, after inner st)

and body_declarations include_ ~owner ~span ~first body around =
  let decls = Module_body.decls body in
  let first_named =
    First_named.within ~around:around.first_named
      (First_named.of_declarations decls)
  in
  inside_body ~owner span around
  |> start ~outer:around ~loaded:around.loaded ~container:Implementation ~owner
       ~origin:around.origin ~first_named ~definitions:around.definitions
  |> first |> read include_ decls

(* What the body declares, and what of that is seen from outside. With a module
   type there are two instances of it, as in this functor:

     module cell(elem : Ord) : CellOf<Key = elem::Key> {
         type Key = elem::Key;            the body starts with what [inherited]
         type Cell = struct { int n; };   defines, and has the rest itself
         int checks = 0;
     }
     module a = cell(int_ord);            `a` has the names of [result]: its
                                          `Cell` is abstract, and it has no
                                          `checks` *)
and read_body include_ ~owner ~ascription ~span body around =
  let read_alone st =
    let inner =
      body_declarations include_ ~owner ~span ~first:Fun.id body st
      |> definitions_owed
    in
    (contents inner |> without_undefined, after inner st)
  in
  match ascription with
  | None ->
      let body, st = read_alone around in
      ({ body; shown = Some body; ascription = None }, st)
  | Some written -> (
      let node = Module_ascription.module_type written in
      match
        (module_type include_ node around, Option.bind node module_type_span)
      with
      | (Known base, st), Some at ->
          let inherited, body, st =
            inheriting_body include_ ~owner ~span body base st
          in
          let result, st =
            matched_instance base
              ~owner:(Symbol.Owner.seen_from_outside owner)
              ~at body st
          in
          let st =
            Option.fold result ~none:st ~some:(fun result ->
                define_functors_in result ~is_sealed:true ~implementation:body
                  ~at st)
          in
          let body = without_undefined ~inherited body in
          ( {
              body;
              shown = result;
              ascription = Some (With_body { base; inherited; result; at });
            },
            st )
      | (_, st), _ ->
          let body, st = read_alone st in
          ({ body; shown = None; ascription = None }, st))

(* The scope with the parameters in it, and what an application has to give for
   them. *)
and parameters include_ functor_ ~(whole : Source.Span.t) st params =
  let scope =
    inside whole st
    |> start ~outer:st ~loaded:st.loaded ~container:Implementation
         ~owner:(Symbol.Owner.parameters_of functor_)
         ~origin:st.origin
         ~first_named:
           (First_named.within ~around:st.first_named First_named.empty)
         ~definitions:st.definitions
  in
  let scope, takes = List.fold ~init:(scope, []) (parameter include_) params in
  (scope, Iarray.of_list (List.rev takes))

(* Each parameter is seen by the module types of those after it. *)
and parameter include_ (st, takes) param =
  let base, st = module_type include_ (Functor_param.module_type param) st in
  let token = Functor_param.name param in
  match (base, declared_name token) with
  | Known base, Some (name, _) ->
      let before = contents st in
      let owner = Symbol.Owner.inside st.owner name in
      let result, st = instantiate base ~owner st in
      ( write_down param (Parameter { before; base; result }) st
        |> add_module token (Known (Plain result)) ~completeness:Defined
             ~naming:Made_here ~deprecated:None,
        Module_of { base; result } :: takes )
  | _ ->
      ( add_module token Unknown ~completeness:Defined ~naming:Made_here
          ~deprecated:None st,
        Reported :: takes )

(* C headers *)

let of_headers ~files ~tags ~unusable_macros entries =
  {
    (empty Module_id.c) with
    header_files = files;
    entities = Names.of_seq (List.to_seq entries);
    tags = Names.of_seq (List.to_seq tags);
    unusable_macros = Names.of_seq (List.to_seq unusable_macros);
  }

(* A file *)

let result st =
  {
    module_ = st.module_;
    noted_names = st.noted_names;
    diagnostics = List.rev st.diagnostics;
  }

let of_interface id ~loaded ~include_ file =
  let decls = File.decls file in
  declarations include_ ~loaded ~container:Interface ~owner:(In_file [])
    ~origin:Interface
    ~first_named:(First_named.of_declarations decls)
    ~definitions:(Name_matching.nothing_declared ())
    (empty id) decls
  |> result

(* The names of the interface are there from the start, but for the modules that
   it only declares and their aliases:

     lib.clmi    module type Shape { int sides(); }
                 module s : Shape;
     lib.clm     module again = s;                       error: `s` is below
                 module s = #include "shape";            now `s` is `shape`  *)
let of_implementation id ~interface ~loaded ~include_ file =
  let decls = File.decls file in
  let interface = Option.value interface ~default:(empty id) in
  let before =
    start ~loaded ~container:Implementation ~owner:(In_file [])
      ~origin:Implementation
      ~first_named:(First_named.of_declarations decls)
      ~definitions:(Name_matching.nothing_declared ())
      {
        interface with
        used = nothing_used;
        written = Source.Offset.Map.empty;
        defined_by_others = Functor_map.empty;
      }
    |> with_modules_of interface
  in
  read_until_right (fun wrong_definitions ->
      read include_ decls { before with wrong_definitions })
  |> definitions_owed |> result
