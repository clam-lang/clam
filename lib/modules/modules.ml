include Modules_intf.Types
module File_path = Path
open Ast
module Diagnostic = Source.Diagnostic
module Module_id = Symbol.Module_id
module Names = String.Map
module Offsets = Map.Make (Int)
module Instance_id = Symbol.Instance_id
module Body_id = Symbol.Body_id

type 'a named = { entry : 'a entry; span : Source.Span.t }

type t = {
  id : Module_id.t;
  header_files : File_path.t list;
  entities : entity entry Names.t;
  modules : module_ entry Names.t;
  undefined_modules : String.Set.t;
      (** those that the interface declares by their module type *)
  module_types : t entry Names.t;
  own_module_types : String.Set.t;
      (** those that are made in it, and can use what it declares. The others
          are names for one from outside. *)
  tags : tag Names.t;
  unusable_macros : unusable_macro Names.t;
  used : used;  (** by its own file, and not seen by other modules *)
  next_index : int;
  bodies : bodies;
  around : t option;  (** what a module type sees *)
  written : written Offsets.t;  (** the module types in the file, by offset *)
}

(** Which bodies of structs and enums are its own, which [has_body] asks. *)
and bodies =
  | Of_file  (** a file: all that have the id of the module *)
  | Written_in of { origin : Body_id.origin; span : Source.Span.t }
      (** a module type that is written, or the body of a functor: those that
          start in its span *)
  | Instance of { instance : Instance_id.t; owner : Symbol.Owner.t }
      (** a `S<N = T>`, or the `m` of a `module m : S = a;`: those of that
          instance, which belong to [owner] *)

and module_ = Plain of t | Functor of t

and written =
  | Body of t
  | Refined of { base : t; result : t }
  | Ascribed of { base : t; result : t; implementation : t; at : Source.Span.t }
  | Declared of { base : t; result : t }
  | Defined of { declared : t; implementation : t; at : Source.Span.t }
  | Parameter of { before : t; base : t; result : t }
  | Functor_body of { owner : Symbol.Owner.t; parameters : t; contents : t }

and used = {
  named_entities : entity named Names.t;
  named_modules : module_ named Names.t;
  named_module_types : t named Names.t;
  opened : opened list;  (** in the order they are written *)
}

and opened = { path : string; contents : t option }
(** [contents] is [None] when the module has been reported. *)

type paired = { path : string list; declared : t; other : t }

let nothing_used =
  {
    named_entities = Names.empty;
    named_modules = Names.empty;
    named_module_types = Names.empty;
    opened = [];
  }

let empty id =
  {
    id;
    header_files = [];
    entities = Names.empty;
    modules = Names.empty;
    undefined_modules = String.Set.empty;
    module_types = Names.empty;
    own_module_types = String.Set.empty;
    tags = Names.empty;
    unusable_macros = Names.empty;
    used = nothing_used;
    next_index = 0;
    bodies = Of_file;
    around = None;
    written = Offsets.empty;
  }

let id m = m.id

let pp_name ppf m =
  match m.bodies with
  | Instance { owner = Module path | Parameter path | Functor { path; _ }; _ }
    ->
      Format.pp_print_string ppf (String.concat "::" path)
  | Instance _ | Of_file | Written_in _ ->
      Format.pp_print_string ppf (Module_id.name m.id)

let header_files m = m.header_files
let find name m = Names.find_opt name m.entities
let find_module name m = Names.find_opt name m.modules
let find_module_type name m = Names.find_opt name m.module_types
let within ~around m = { m with around = Some around }
let written ~start m = Offsets.find_opt start m.written
let next_index m = m.next_index

type functor_body = { owner : Symbol.Owner.t; names : t; decls : decl list }

let in_functor decl m =
  match (Module_decl.form decl, span decl) with
  | Some (Functor_with_body { body; _ }), Some { start; _ } -> (
      match written ~start m with
      | Some (Functor_body { owner; parameters; contents }) ->
          let around = within ~around:m parameters in
          Some
            {
              owner;
              names = within ~around contents;
              decls = Module_body.decls body;
            }
      | Some
          ( Body _ | Refined _ | Ascribed _ | Declared _ | Defined _
          | Parameter _ )
      | None ->
          None)
  | ( Some
        ( Functor_with_body _ | Functor_declared _ | Module_with_body _
        | Module_bound _ | Module_declared ),
      _ )
  | None, _ ->
      None

let entities m =
  Names.bindings m.entities
  |> List.filter_map (function
    | _, Known entity -> Some entity
    | _, (Unknown | Not_implemented _) -> None)

let rec nested_pairs path declared other =
  let nested name =
    match (find_module name declared, find_module name other) with
    | Some (Known (Plain declared)), Some (Known (Plain other)) ->
        nested_pairs (path @ [ name ]) declared other
    | _ -> []
  in
  { path; declared; other }
  :: List.concat_map nested (String.Set.elements declared.undefined_modules)

let pair_with declared other = nested_pairs [] declared other

let pair_module_types pairs =
  let module_type_of { path; other; _ } name wanted =
    match (wanted, find_module_type name other) with
    | Known wanted, Some (Known found) when wanted != found ->
        Some (nested_pairs (path @ [ name ]) wanted found)
    | _ -> None
  in
  pairs
  |> List.concat_map (fun pair ->
      Names.bindings pair.declared.module_types
      |> List.filter_map (fun (name, wanted) -> module_type_of pair name wanted))

let symbol_in m symbol =
  match find (Symbol.name symbol) m with
  | Some (Known (entity : entity)) -> Some entity.symbol
  | Some (Unknown | Not_implemented _) | None -> None

let counterpart pairs symbol =
  pairs
  |> List.find_map (fun { declared; other; _ } ->
      match symbol_in declared symbol with
      | Some own when Symbol.equal own symbol -> symbol_in other symbol
      | Some _ | None -> None)

let has_body m id =
  Module_id.equal m.id (Body_id.module_id id)
  &&
  match (m.bodies, Body_id.instance id) with
  | Of_file, _ -> true
  | Written_in { origin; span }, None ->
      let start = Body_id.start id in
      Body_id.origin id = origin && span.start <= start && start < span.stop
  | Instance { instance; _ }, Some other -> Instance_id.equal instance other
  | Written_in _, Some _ | Instance _, None -> false

let instance_body m id =
  match m.bodies with
  | Instance { instance; owner } -> Body_id.instantiate id instance ~owner
  | Of_file | Written_in _ -> failwith "a module type that is not an instance"

(** Where a name that the module declares itself was declared. *)
type earlier = Declared_at of Source.Span.t | In_interface

type taken = {
  entity : string -> earlier option;
  module_ : string -> earlier option;
  module_type : string -> earlier option;
}
(** What the module declares itself, which a [using] cannot name again. *)

(** What the declarations are written in. *)
type place = Interface | Implementation | Module_type

(* What a declaration does for its name. *)
type role =
  | Declares  (** `int f();`, or `type T;` and `int x;` in an interface *)
  | Defines  (** [int f() { return 1; }], `type T = int;` *)
  | Declares_extern  (** `extern int f();`: the definition is a C symbol's *)

type declared = { role : role; kind : entity_kind; span : Source.Span.t }

type first_named = {
  for_modules : Source.Span.t Names.t;
  for_module_types : Source.Span.t Names.t;
}
(** Where a whole file or module type first gives each name that a module, or a
    module type, can have. *)

let nothing_named =
  { for_modules = Names.empty; for_module_types = Names.empty }

type awaited = {
  declared_as : module_ entry;
  aliases : module_ entry Names.t;
      (** of the module or of one inside it, as `module again = s;` in the
          interface *)
}
(** A module that the interface only declares, until the file defines it. *)

(** How a module type in a module differs from the one of its name in the module
    type that the module is given. *)
type difference =
  | Not_in_module of string
  | Only_in_module of string
  | Kind of { name : string; wanted : entity_kind; found : entity_kind }
  | Abstract_in_one of string
  | Another_module of string

(* The difference is in the module type [outer], so it is named from there. *)
let inside_module_type outer =
  let inside name = outer ^ "::" ^ name in
  function
  | Not_in_module name -> Not_in_module (inside name)
  | Only_in_module name -> Only_in_module (inside name)
  | Kind { name; wanted; found } -> Kind { name = inside name; wanted; found }
  | Abstract_in_one name -> Abstract_in_one (inside name)
  | Another_module name -> Another_module (inside name)

type state = {
  module_ : t;
  first_index : int;  (** of what is made in it *)
  place : place;
  origin : Body_id.origin;  (** of the file *)
  declared : declared Names.t;  (** by this file, so far *)
  declared_modules : Source.Span.t Names.t;
  declared_module_types : Source.Span.t Names.t;
  interface_modules : module_ entry Names.t;
  awaited_modules : awaited Names.t;
      (** those that the interface declares by their module type, and that this
          file has not defined so far. No path finds them. *)
  definitions : t Instance_id.Map.t;
      (** what this file defines each module of the interface as, and each
          module that is declared inside one *)
  owner : Symbol.Owner.t;  (** of what is declared *)
  first_named : first_named;
  diagnostics : Diagnostic.t list;  (** the last one first *)
}
(** What has been read so far. Each function below that takes a declaration
    takes the state before it and gives the one after. *)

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

let module_not_defined name =
  Diagnostic.file_error
    (Format.asprintf
       "missing definition of `%s`, a module that the module's interface \
        declares"
       name)

let module_declared_here name span =
  Diagnostic.error span ~label:"missing a definition"
    ~notes:
      [
        Help
          (Format.asprintf "say which module it is: `module %s : S = a;`" name);
        Note "only an interface can declare a module by its module type alone";
      ]
    (Format.asprintf "module `%s` is declared but not defined" name)

let initializer_in ~place span =
  Diagnostic.error span ~label:"not allowed here"
    ~notes:[ Help "give the variable its value where the module defines it" ]
    (Format.asprintf "variable with an initializer in %s" place)

let abstract_type_in_module span =
  Diagnostic.error span ~label:"missing a definition"
    ~notes:[ Help "define it with `type N = T;`" ]
    "abstract type outside of an interface or a module type"

let body_in_interface span =
  Diagnostic.error span ~label:"defined here"
    ~notes:[ Help "define it in the `.clm` file" ]
    "function defined in an interface"

let body_in_module_type span =
  Diagnostic.error span ~label:"defined here"
    ~notes:[ Help "define it in the modules that have this type" ]
    "function defined in a module type"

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
  Diagnostic.error span ~label:"part of the cycle"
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

let no_module_type name span =
  Diagnostic.error span ~label:"not found in this scope"
    (Format.asprintf "cannot find module type `%s` in this scope" name)

let no_module_type_in name span ~module_name =
  Diagnostic.error span
    ~label:(Format.asprintf "not found in `%s`" module_name)
    (Format.asprintf "cannot find module type `%s` in module `%s`" name
       module_name)

let no_type_to_define name span =
  Diagnostic.error span ~label:"not found in this module type"
    (Format.asprintf "cannot find type `%s` in this module type" name)

let kind_not_as_asked name span ~wanted ~found =
  Diagnostic.error span
    ~label:(Format.asprintf "`%s` is %a here" name pp_kind found)
    (Format.asprintf "`%s` is %a in the module type" name pp_kind wanted)

let not_the_same ?(notes = []) ~what name span =
  Diagnostic.error span ~label:"has another one"
    ~notes:(List.map (fun note -> Diagnostic.Note note) notes)
    (Format.asprintf "%s `%s` is not the one in the module type" what name)

let module_type_not_the_same name difference span =
  let note =
    match difference with
    | Not_in_module name ->
        Format.asprintf "`%s` is not in the one of the module" name
    | Only_in_module name ->
        Format.asprintf "`%s` is only in the one of the module" name
    | Kind { name; wanted; found } ->
        Format.asprintf "`%s` is %a in the module type, and %a in the module"
          name pp_kind wanted pp_kind found
    | Abstract_in_one name ->
        Format.asprintf "the type `%s` is abstract in only one of them" name
    | Another_module name ->
        Format.asprintf "the module `%s` is not the same in both" name
  in
  not_the_same ~notes:[ note ] ~what:"module type" name span

let functor_not_applied name span =
  Diagnostic.error span ~label:"functor, not a module"
    ~notes:
      [
        Note
          (Format.asprintf
             "`%s` makes a module when it is applied to its arguments" name);
      ]
    (Format.asprintf "expected a module, found the functor `%s`" name)

let not_all_declared names span =
  let names = List.map (Format.asprintf "`%s`") names in
  Diagnostic.error span
    ~label:(Format.asprintf "missing %s" (String.concat ", " names))
    "module does not have everything that its module type declares"

let used_before_declared name span ~declared =
  Diagnostic.error span ~label:"used before its declaration"
    ~related:[ (declared, Format.asprintf "`%s` declared here" name) ]
    ~notes:
      [
        Note
          "the path of a module or a module type in a declaration sees only \
           what is above it";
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

(* What the last name of a path is, in the module the rest of it names. [member]
   and [through] take turns, one name each. For `draw::shape::Point`, once
   `draw` is found:

     member draw   `shape`    there is more, so find_module "shape" in draw
     through       `::`       that is a module, so go on in it
     member shape  `Point`    the last name, so [last] says what it is

   [last] is what differs between a path to an entity, to a tag, to a module and
   to a module type. *)
let rec member module_ ~module_name ~last (token : Token.t) rest =
  match (Token.name token, rest) with
  | None, _ -> Ok None
  | Some name, [] -> last module_ ~module_name token name
  | Some name, next :: rest ->
      find_module name module_
      |> through name token.span ~last next rest
           ~missing:(no_module_in name token.span ~module_name)

and through module_name span ~last next rest ~missing = function
  | Some (Known (Plain module_)) -> member module_ ~module_name ~last next rest
  | Some (Known (Functor _)) -> Error (functor_not_applied module_name span)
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
      Module_id.equal (Symbol.module_id symbol) Module_id.c
  | Not_implemented _, Not_implemented _ | Unknown, _ | _, Unknown -> true

(* Every list of headers is a module with the one id, and one that is given a
   module type has that of its file. *)
let same_module a b =
  match (a, b) with
  | ( Known (Plain ({ bodies = Of_file; _ } as a)),
      Known (Plain ({ bodies = Of_file; _ } as b)) ) ->
      a == b
      || (Module_id.equal a.id b.id && not (Module_id.equal a.id Module_id.c))
  | Known (Plain a), Known (Plain b) | Known (Functor a), Known (Functor b) ->
      a == b
  | Known (Plain _), Known (Functor _) | Known (Functor _), Known (Plain _) ->
      false
  | (Known _ | Unknown | Not_implemented _), _ -> true

(* Each is made where it is declared, and shared by all who name it. *)
let same_module_type a b =
  match (a, b) with
  | Known a, Known b -> a == b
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

let used_module_type token =
  used_entry
    (fun used -> used.named_module_types)
    find_module_type ~same:same_module_type token

let rec opened { used; around; _ } =
  used.opened @ Option.fold ~none:[] ~some:opened around

(* A module that was not found could have had any name. *)
let missing module_ diagnostic =
  if
    List.exists
      (fun { contents; _ } -> Option.is_none contents)
      (opened module_)
  then Ok None
  else Error diagnostic

(* What the module declares hides what its `using`s bring in, and both hide what
   is around it. In

     type Id = int;
     module type Outer {
         type Key;
         module type Inner { type Item; void put(Item* item, Key* key, Id id); }
     }

   the names in `Inner` are looked up in `Inner`, then in `Outer`, which is
   [around] it, and then in the file, which is [around] `Outer`.

   [own] finds a name among what a module declares, and [in_used] among what its
   `using`s bring in. They are for an entity, a module or a module type. *)
let rec at_top ~own ~in_used module_ =
  match own module_ with
  | Some entry -> Some (Ok entry)
  | None -> (
      match in_used module_.used with
      | Some found -> Some found
      | None -> Option.and_then (at_top ~own ~in_used) module_.around)

let known_at_top module_ ~otherwise = function
  | Some (Ok (Known found)) -> Ok (Some found)
  | Some (Ok (Unknown | Not_implemented _)) -> Ok None
  | Some (Error diagnostic) -> Error diagnostic
  | None -> missing module_ otherwise

let module_at_top module_ (token : Token.t) name =
  at_top module_ ~own:(find_module name) ~in_used:(used_module token name)
  |> known_at_top module_ ~otherwise:(no_module name token.span)

let module_type_at_top module_ (token : Token.t) name =
  at_top module_ ~own:(find_module_type name)
    ~in_used:(used_module_type token name)
  |> known_at_top module_ ~otherwise:(no_module_type name token.span)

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
      List.filter_map (fun { contents; _ } -> contents) (opened module_)
      |> explained name token ~otherwise:(not_declared name token.span)
      |> missing module_

let from_top module_ (first : Token.t) name ~last next rest =
  match module_at_top module_ first name with
  | Ok (Some (Functor _)) -> Error (functor_not_applied name first.span)
  | Ok (Some (Plain m)) -> member m ~module_name:name ~last next rest
  | Ok None -> Ok None
  | Error diagnostic -> Error diagnostic

let entity module_ ~module_name (token : Token.t) name =
  find name module_
  |> entry_or_missing token
       (explained name token [ module_ ]
          ~otherwise:(not_in_module name token.span ~module_name))

(* What a path stands for. [alone] looks up a path of one name, as `area`, and
   [last] the last name of a longer one, as `area` in `shape::area`. *)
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
  let plain = function
    | Some (Plain m) -> Some m
    | Some (Functor _) | None -> None
  in
  let at_top token name =
    module_at_top module_ token name |> Result.to_option |> Option.join |> plain
  in
  let inside module_ _ name =
    match find_module name module_ with
    | Some (Known m) -> plain (Some m)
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

(* The paths in [using]s, aliases and module types *)

let nested find ~missing module_ ~module_name (token : Token.t) name =
  match find name module_ with
  | Some (Known found) -> Ok (Some found)
  | Some (Unknown | Not_implemented _) -> Ok None
  | None -> Error (missing name token.span ~module_name)

let nested_module = nested find_module ~missing:no_module_in
let nested_module_type = nested find_module_type ~missing:no_module_type_in

let rec is_module_name name ({ modules; used; around; _ } : t) =
  Names.mem name modules
  || Names.mem name used.named_modules
  || Option.exists (is_module_name name) around

let rec is_module_type_name name ({ module_types; used; around; _ } : t) =
  Names.mem name module_types
  || Names.mem name used.named_module_types
  || Option.exists (is_module_type_name name) around

(* The error for a name that the file gives only further down:

     module v = vec;                  error: `vec` is used before it is declared
     module vec = #include "vec";

   It is an error too if there is a `vec` in a module that is opened whole
   above. `vec` would be that one here, and the one below in the rest of the
   file. *)
let declared_below (token : Token.t) ~first_named ~is_known module_ =
  let below name =
    Names.find_opt name first_named
    |> Option.map (fun declared -> (name, declared))
  in
  match Token.name token |> Option.and_then below with
  | Some (name, (declared : Source.Span.t))
    when declared.start > token.span.start && not (is_known name module_) ->
      Some (used_before_declared name token.span ~declared)
  | Some _ | None -> None

let module_below token ~(first_named : first_named) module_ =
  declared_below token ~first_named:first_named.for_modules
    ~is_known:is_module_name module_

let module_type_below token ~(first_named : first_named) module_ =
  declared_below token ~first_named:first_named.for_module_types
    ~is_known:is_module_type_name module_

let unless_below below lookup =
  match below with Some diagnostic -> Error diagnostic | None -> lookup ()

(* The module or functor a path stands for, with what has been read of the file so
   far. *)
let module_of_path ~first_named segments module_ =
  let below =
    match segments with
    | [] -> None
    | first :: _ -> module_below first ~first_named module_
  in
  unless_below below @@ fun () ->
  along segments module_ ~alone:module_at_top ~last:nested_module

(* [last] is the last name of the path to [found]. *)
let plain_module (last : Token.t) found =
  match (found, Token.name last) with
  | Ok (Some (Plain module_)), _ -> Ok (Some module_)
  | Ok (Some (Functor _)), Some name ->
      Error (functor_not_applied name last.span)
  | Ok (Some (Functor _)), None | Ok None, _ -> Ok None
  | Error diagnostic, _ -> Error diagnostic

let module_type_of_path ~first_named segments module_ =
  let below =
    match segments with
    | [] -> None
    | [ only ] -> module_type_below only ~first_named module_
    | first :: _ :: _ -> module_below first ~first_named module_
  in
  unless_below below @@ fun () ->
  along segments module_ ~alone:module_type_at_top ~last:nested_module_type

(* [using] *)

let pp_segments ppf segments =
  let pp_separator ppf () = Format.pp_print_string ppf "::" in
  let pp_segment ppf (token : Token.t) = Token.pp_spelling ppf token.kind in
  Format.pp_print_list ~pp_sep:pp_separator pp_segment ppf segments

(* Adds what a `using` names to [names], those that the `using`s before it gave.
   Naming the same thing twice is fine. A name that the file declares itself
   ([taken]), or that an earlier `using` gave another thing, is an error. *)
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

type brought = {
  as_entity : entity entry option;
  as_module : module_ entry option;
  as_module_type : t entry option;
}
(** What a name is in the module a [using] takes it from. *)

let brought source ~module_name (token : Token.t) name =
  let unknown =
    {
      as_entity = Some Unknown;
      as_module = Some Unknown;
      as_module_type = Some Unknown;
    }
  in
  match source with
  | None -> (unknown, [])
  | Some m -> (
      let as_entity = find name m in
      let as_module = find_module name m in
      let as_module_type = find_module_type name m in
      match
        (as_entity, as_module, as_module_type, Names.find_opt name m.tags)
      with
      | None, None, None, Some { kind; _ } ->
          (unknown, [ tag_in_using name token.span ~module_name kind ])
      | None, None, None, None ->
          ( unknown,
            [
              explained name token [ m ]
                ~otherwise:(not_in_module name token.span ~module_name);
            ] )
      | _ -> ({ as_entity; as_module; as_module_type }, []))

(* Brings in one name of `using m::{a, b};`. A name can stand for a module, a
   module type and a function or the like, all at once, and all are brought
   in. *)
let use_name ~(taken : taken) source ~module_name (used, diagnostics)
    (token : Token.t) =
  match Token.name token with
  | None -> (used, diagnostics)
  | Some name ->
      let { as_entity; as_module; as_module_type }, missing =
        brought source ~module_name token name
      in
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
        add ~same:same_entity ~taken:taken.entity as_entity used.named_entities
      in
      let named_modules, module_clash =
        add ~same:same_module ~taken:taken.module_ as_module used.named_modules
      in
      let named_module_types, module_type_clash =
        add ~same:same_module_type ~taken:taken.module_type as_module_type
          used.named_module_types
      in
      ( { used with named_entities; named_modules; named_module_types },
        diagnostics @ missing @ entity_clash @ module_clash @ module_type_clash
      )

let rec all_but_last = function
  | [] | [ _ ] -> []
  | first :: rest -> first :: all_but_last rest

let using ~taken ~first_named decl module_ =
  let used = module_.used in
  let source segments =
    match List.rev segments with
    | [] -> (None, [])
    | last :: _ -> (
        match
          module_of_path ~first_named segments module_ |> plain_module last
        with
        | Ok source -> (source, [])
        | Error diagnostic -> (None, [ diagnostic ]))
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
  let symbol =
    Symbol.make ~owner:st.owner module_.id ~index:module_.next_index name
  in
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

(* The first declaration in the `.clm` of a name that the interface has:

     `.clmi`                `.clm`
     int f();               int f() { return 1; }    f is complete now
     int f();               int f();                 still owed
     int f();               extern int f();          error, extern only here
     extern int f();        extern int f();          fine
     extern int f();        int f() { return 1; }    error, extern only there
     type T = int;          type T = int;            error, defined twice
     int f();               type f = int;            error, another kind *)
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

(* Takes a declaration of [name], which is one of four:

     it clashes with one above        reported, and that one counts
     the interface has it             [implement]
     it is declared above, and fits   [declare_again]
     it is new                        [add_new], which gives it a symbol *)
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
let function_role decl place ~extern =
  match (extern, Fn_decl.body decl, place) with
  | true, _, _ -> Declares_extern
  | false, Some _, Implementation -> Defines
  | false, None, _ | false, Some _, (Interface | Module_type) -> Declares

let misplaced_body decl ~extern st =
  match (Option.bind (Fn_decl.body decl) span, extern, st.place) with
  | Some span, true, _ -> report (extern_with_body span) st
  | Some span, false, Interface -> report (body_in_interface span) st
  | Some span, false, Module_type -> report (body_in_module_type span) st
  | Some _, false, Implementation | None, _, _ -> st

let is_constexpr decl =
  List.exists
    (fun (token : Token.t) -> token.kind = Constexpr)
    (Var_decl.storage_specifiers decl)

let misplaced_initializer variable ~extern st =
  match
    (Option.bind (Variable.initializer_ variable) expr_span, extern, st.place)
  with
  | Some span, true, _ -> report (extern_with_initializer span) st
  | Some span, false, Interface ->
      report (initializer_in ~place:"an interface" span) st
  | Some span, false, Module_type ->
      report (initializer_in ~place:"a module type" span) st
  | Some _, false, Implementation | None, _, _ -> st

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
      let role = function_role decl st.place ~extern in
      st
      |> specifiers (Fn_decl.storage_specifiers decl)
      |> misplaced_body decl ~extern
      |> declare_token name ~kind:Function ~role

let variable_role st ~extern =
  match (extern, st.place) with
  | true, _ -> Declares_extern
  | false, (Interface | Module_type) -> Declares
  | false, Implementation -> Defines

let variables decl st =
  let extern = Var_decl.is_extern decl in
  let role = variable_role st ~extern in
  let st =
    st
    |> specifiers (Var_decl.storage_specifiers decl)
    |> enumerators (Var_decl.ty decl)
  in
  Var_decl.variables decl
  |> List.fold ~init:st (fun st variable ->
      st
      |> (if is_constexpr decl then Fun.id
          else misplaced_initializer variable ~extern)
      |> declare_token (Variable.name variable) ~kind:Variable ~role)

let abstract_type decl name st =
  match (st.place, span decl) with
  | (Interface | Module_type), _ ->
      declare_token name ~kind:Type ~role:Declares st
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

(* Whether a name can be given to a module or a module type here. [bound] is
   what it already is in the module. *)
let can_declare name span ~declared ~bound ~used =
  match
    (Names.find_opt name declared, Names.find_opt name bound, used name)
  with
  | Some earlier, _, _
  | ( None,
      (Some Unknown | None),
      Some { entry = Known _ | Not_implemented _; span = earlier } ) ->
      Error (declared_twice name span ~earlier)
  | None, Some (Known _ | Not_implemented _), _ ->
      Error (supplied_by_interface name span)
  | None, (Some Unknown | None), (Some { entry = Unknown; _ } | None) -> Ok ()

let declaring token st ~can_declare ~add =
  match declared_name token with
  | None -> st
  | Some (name, span) -> (
      match can_declare name span with
      | Ok () -> add name span
      | Error diagnostic -> report diagnostic st)

let add_module token entry ~completeness st =
  let ({ modules; undefined_modules; used; _ } as module_) = st.module_ in
  declaring token st
    ~can_declare:
      (can_declare ~declared:st.declared_modules ~bound:st.interface_modules
         ~used:(fun name -> Names.find_opt name used.named_modules))
    ~add:(fun name span ->
      let modules = Names.add name entry modules in
      let undefined_modules =
        match completeness with
        | Needs_definition -> String.Set.add name undefined_modules
        | Complete -> undefined_modules
      in
      {
        st with
        module_ = { module_ with modules; undefined_modules };
        declared_modules = Names.add name span st.declared_modules;
      })

(* Whether a module type was made since the start of the one that is read. Each
   takes numbers for what it declares, and one that takes none can use nothing.

     module type Outer {
         type T;
         module type In { T* get(); }        made in `Outer`
         module type Again = In;             the same one
         module type Other = Ord;            not, it is from outside
     } *)
let is_made_in { module_; first_index; _ } = function
  | Known (made : t) ->
      Module_id.equal made.id module_.id && made.next_index > first_index
  | Unknown | Not_implemented _ -> false

let add_module_type token entry st =
  let ({ module_types; own_module_types; used; _ } as module_) = st.module_ in
  declaring token st
    ~can_declare:
      (can_declare ~declared:st.declared_module_types ~bound:module_types
         ~used:(fun name -> Names.find_opt name used.named_module_types))
    ~add:(fun name span ->
      let module_types = Names.add name entry module_types in
      let own_module_types =
        if is_made_in st entry then String.Set.add name own_module_types
        else own_module_types
      in
      {
        st with
        module_ = { module_ with module_types; own_module_types };
        declared_module_types = Names.add name span st.declared_module_types;
      })

let included_file include_ file name span =
  match include_ file with
  | Included m -> Ok (Some m)
  | Leads_to_root -> Ok None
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

let known_or_report st = function
  | Ok (Some found) -> (Known found, st)
  | Ok None -> (Unknown, st)
  | Error diagnostic -> (Unknown, report diagnostic st)

let plain (included : t option) =
  Option.map (fun included -> Plain included) included

let included_entry include_ macro st =
  match span macro with
  | None -> (Unknown, st)
  | Some span ->
      included include_ macro span |> Result.map plain |> known_or_report st

let module_expr_span = function
  | Me_path node -> span node
  | Me_macro node -> span node
  | Me_apply node -> span node
  | Me_switch node -> span node
  | Me_error node -> span node

let included_name = function
  | Me_macro macro when Include.is_include macro -> (
      match Include.of_macro macro with
      | Module name -> Some name
      | C_headers _ | System_module | Source_extension _ | Several_modules
      | Malformed ->
          None)
  | Me_macro _ | Me_path _ | Me_apply _ | Me_switch _ | Me_error _ -> None

let rec included_modules = function
  | Decl_module decl -> (
      let by_module_type =
        Module_decl.ascription decl
        |> Option.and_then Module_ascription.module_type
        |> included_by_module_type
      in
      match Module_decl.form decl with
      | Some (Module_bound expr) ->
          by_module_type @ Option.to_list (included_name expr)
      | Some (Functor_with_body { params; body }) ->
          List.concat_map
            (fun param ->
              included_by_module_type (Functor_param.module_type param))
            params
          @ List.concat_map included_modules (Module_body.decls body)
      | Some (Module_with_body _ | Functor_declared _ | Module_declared) | None
        ->
          by_module_type)
  | Decl_module_type decl ->
      included_by_module_type (Module_type_decl.module_type decl)
  | Decl_type _ | Decl_var _ | Decl_fn _ | Decl_static_assert _ | Decl_macro _
  | Decl_attr _ | Decl_using _ | Decl_error _ ->
      []

and included_by_module_type = function
  | Some (Mt_body body) -> List.concat_map included_modules (Mt_body.decls body)
  | Some (Mt_path _ | Mt_with _ | Mt_error _) | None -> []

let named_module path st =
  let segments = path |> Option.fold ~none:[] ~some:Path.segments in
  module_of_path ~first_named:st.first_named segments st.module_
  |> known_or_report st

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
  | ((Unknown | Not_implemented _) as entry), _ -> (entry, st)

(* What the declaration binds its name to. *)
let bound include_ decl expr st =
  let not_implemented what = (Unknown, not_implemented_node decl what st) in
  match expr with
  | Me_macro macro when Include.is_include macro ->
      included_entry include_ macro st
  | Me_macro _ -> not_implemented "this macro as a module is"
  | Me_path path -> named_module (Me_path.path path) st
  | Me_apply _ -> not_implemented "functor applications are"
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
        earlier name (Names.find_opt name st.declared_modules) (fun name _ ->
            Names.find_opt name st.interface_modules));
    module_type =
      (fun name ->
        earlier name
          (Names.find_opt name st.declared_module_types)
          find_module_type);
  }

let use decl st =
  let used, diagnostics =
    using ~taken:(taken_by_file st) ~first_named:st.first_named decl st.module_
  in
  { st with module_ = { st.module_ with used } }
  |> List.fold_right report diagnostics

let names_of_using decl =
  match Using_decl.form decl with
  | Some (Using_name path) -> (
      match List.rev (Path.segments path) with
      | last :: _ -> [ last ]
      | [] -> [])
  | Some (Using_names { names; _ }) -> names
  | Some (Using_module _) | None -> []

(* For modules, and for module types. A name given by a [using] can be either. *)
let names_given = function
  | Decl_module decl -> (Option.to_list (Module_decl.name decl), [])
  | Decl_module_type decl -> ([], Option.to_list (Module_type_decl.name decl))
  | Decl_using decl ->
      let names = names_of_using decl in
      (names, names)
  | Decl_fn _ | Decl_var _ | Decl_type _ | Decl_static_assert _ | Decl_macro _
  | Decl_attr _ | Decl_error _ ->
      ([], [])

let first_named decls =
  let add names (token : Token.t) =
    match Token.name token with
    | Some name when not (Names.mem name names) ->
        Names.add name token.span names
    | Some _ | None -> names
  in
  decls |> List.map names_given
  |> List.fold ~init:nothing_named
       (fun { for_modules; for_module_types } (modules, module_types) ->
         {
           for_modules = List.fold ~init:for_modules add modules;
           for_module_types = List.fold ~init:for_module_types add module_types;
         })

let either_named inner outer =
  let first _ inner _ = Some inner in
  {
    for_modules = Names.union first inner.for_modules outer.for_modules;
    for_module_types =
      Names.union first inner.for_module_types outer.for_module_types;
  }

(* Module types *)

(* An instance of [base]: the same declarations, each with a symbol of its own.

     module type Ord { type Key; int compare(Key a, Key b); }
     module type Ints = Ord<Key = int>;

     Ord    Key#0  compare#1
     Ints   Key#3  compare#4      and 2 is the index of the instance

   The instance takes an index of the symbols, so that no two instances of a
   module are equal. `Key` is still abstract here, and [define_type] then
   completes it.

   A module in [base] that is only declared, as `module inner : T;`, has an
   instance of its own in each instance of [base]. One that is bound with `=` is
   the same module in all of them, unless it is another name for one that is
   declared:

     module type Outer {              an instance x of Outer
         module inner : Inner;        x::inner   a new instance of Inner
         module shape = shape;        x::shape   shape
         module again = inner;        x::again   x::inner
     }

   A module type that is made in [base] can use the types of [base], so each
   instance has one of its own too:

     module type Outer {              an instance x of Outer
         type T;                      x::T
         module type In {             x::In, in which
             T* get();                  get returns an x::T*
         }
     }

   An alias sees only what is above it. So the declared modules are made in the
   order in which they are written, and each alias finds its own in [made]. *)
type made = {
  next_index : int;
  instances : t Instance_id.Map.t;
      (** by the instance in [base] that each stands for *)
}

let declared_in_order m =
  let instance_of name =
    match Names.find_opt name m.modules with
    | Some (Known (Plain ({ bodies = Instance { instance; _ }; _ } as nested)))
      ->
        Some (instance, (name, nested))
    | Some (Known (Plain { bodies = Of_file | Written_in _; _ })) ->
        failwith "a declared module that is not an instance"
    | Some (Known (Functor _)) -> failwith "a functor that has no body"
    | Some (Unknown | Not_implemented _) | None -> None
  in
  String.Set.elements m.undefined_modules
  |> List.filter_map instance_of
  |> List.sort (fun (a, _) (b, _) -> Instance_id.compare a b)
  |> List.map snd

let follow_alias instances = function
  | Known (Plain { bodies = Instance { instance; _ }; _ }) as entry ->
      Instance_id.Map.find_opt instance instances
      |> Option.fold ~none:entry ~some:(fun made -> Known (Plain made))
  | (Known (Plain _ | Functor _) | Unknown | Not_implemented _) as entry ->
      entry

let add_made ~from ~into instances =
  match from.bodies with
  | Instance { instance; _ } -> Instance_id.Map.add instance into instances
  | Of_file | Written_in _ -> instances

let rec instantiate_from made base ~id ~owner =
  let index = made.next_index in
  let instantiate_entity name entry (entities, index) =
    match entry with
    | Known entity ->
        let symbol = Symbol.make ~owner id ~index name in
        (Names.add name (Known { entity with symbol }) entities, index + 1)
    | Unknown | Not_implemented _ -> (Names.add name entry entities, index)
  in
  let instantiate_module (modules, made) (name, nested) =
    let instance, made =
      instantiate_from made nested ~id ~owner:(Symbol.Owner.inside owner name)
    in
    (Names.add name (Known (Plain instance)) modules, made)
  in
  let entities, next_index =
    Names.fold instantiate_entity base.entities (Names.empty, index + 1)
  in
  let modules, made =
    declared_in_order base
    |> List.fold
         ~init:(base.modules, { made with next_index })
         instantiate_module
  in
  let instantiate_module_type name (module_types, made) =
    match Names.find name module_types with
    | Known nested ->
        let instance, made =
          instantiate_from made nested ~id ~owner:Module_type
        in
        (Names.add name (Known instance) module_types, made)
    | Unknown | Not_implemented _ -> (module_types, made)
  in
  let module_types, made =
    String.Set.fold instantiate_module_type base.own_module_types
      (base.module_types, made)
  in
  let result =
    {
      base with
      id;
      next_index = made.next_index;
      module_types;
      entities;
      modules = Names.map (follow_alias made.instances) modules;
      bodies = Instance { instance = Instance_id.make id ~index; owner };
    }
  in
  let instances = add_made ~from:base ~into:result made.instances in
  (result, { made with instances })

let instantiate base ~owner st =
  let { id; next_index; _ } = st.module_ in
  let instance, { next_index; _ } =
    instantiate_from
      { next_index; instances = Instance_id.Map.empty }
      base ~id ~owner
  in
  (instance, { st with module_ = { st.module_ with next_index } })

let write_down_at ({ start; _ } : Source.Span.t) written st =
  let module_ = st.module_ in
  let written = Offsets.add start written module_.written in
  { st with module_ = { module_ with written } }

let write_down node written st =
  match span node with None -> st | Some span -> write_down_at span written st

type refined = {
  result : t;
  given : Source.Span.t Names.t;  (** the types that have been given *)
}

(* Takes one `N = T` of `S<N = T>`. `N` must be an abstract type of `S` that has
   not been given yet, and is complete from here on. `T` is for `Interface`. *)
let define_type binding ({ result; given }, st) =
  match declared_name (Type_binding.name binding) with
  | None -> ({ result; given }, st)
  | Some (name, span) -> (
      let rejected diagnostic = ({ result; given }, report diagnostic st) in
      match (Names.find_opt name given, find name result) with
      | Some earlier, _ -> rejected (declared_twice name span ~earlier)
      | None, Some (Known ({ kind = Type; _ } as entity)) ->
          let entry = Known { entity with completeness = Complete } in
          let entities = Names.add name entry result.entities in
          ( {
              result = { result with entities };
              given = Names.add name span given;
            },
            st )
      | None, Some (Unknown | Not_implemented _) -> ({ result; given }, st)
      | None, (Some (Known { kind = Function | Variable | Constant; _ }) | None)
        ->
          rejected (no_type_to_define name span))

let named_module_type path st =
  let segments = path |> Option.fold ~none:[] ~some:Path.segments in
  module_type_of_path ~first_named:st.first_named segments st.module_
  |> known_or_report st

let refined node st =
  match named_module_type (Mt_with.path node) st with
  | Known base, st ->
      let instance, st = instantiate base ~owner:Module_type st in
      let { result; _ }, st =
        Mt_with.bindings node
        |> List.fold
             ~init:({ result = instance; given = Names.empty }, st)
             (fun refined binding -> define_type binding refined)
      in
      (Known result, write_down node (Refined { base; result }) st)
  | ((Unknown | Not_implemented _) as entry), st -> (entry, st)

(* Whether a module has what a module type asks for, by name. The types are for
   [Interface]. *)

type unmatched = { missing : string list; differing : Diagnostic.t list }

type compared = {
  pairs : paired list;
  of_module_type : paired list;
      (** what the module type declares, each with itself *)
  defined_as : t Instance_id.Map.t;  (** the [definitions] of the state *)
}
(** The modules that a name can stand for on the two sides. *)

let written_path path name = String.concat "::" (path @ [ name ])

let match_entity span ~path implementation unmatched name entry =
  let found = find name implementation in
  let name = written_path path name in
  match (entry, found) with
  | (Unknown | Not_implemented _), _ | _, Some Unknown -> unmatched
  | Known (wanted : entity), Some (Known found) when wanted.kind = found.kind ->
      unmatched
  | Known wanted, Some (Known found) ->
      let diagnostic =
        kind_not_as_asked name span ~wanted:wanted.kind ~found:found.kind
      in
      { unmatched with differing = diagnostic :: unmatched.differing }
  | Known _, Some (Not_implemented what) ->
      let diagnostic = Diagnostic.not_implemented span what in
      { unmatched with differing = diagnostic :: unmatched.differing }
  | Known _, None -> { unmatched with missing = name :: unmatched.missing }

(* A module that is declared by its module type has it already, so only a functor
   cannot be there. *)
let match_module span ~path implementation unmatched name _ =
  match find_module name implementation with
  | None ->
      let name = written_path path name in
      { unmatched with missing = name :: unmatched.missing }
  | Some (Known (Functor _)) ->
      let diagnostic = functor_not_applied (written_path path name) span in
      { unmatched with differing = diagnostic :: unmatched.differing }
  | Some (Known (Plain _) | Unknown | Not_implemented _) -> unmatched

(* What a module type binds with `=` has to be that same module, and an alias of
   one that it declares has to be what that one is matched with:

     module type Outer {                  // a.clm
         module inner : Inner;            module inner = #include "shape";
         module again = inner;            module again = inner;
     }

   `again` in `a` is `shape`, which is right as `inner` is `shape` too. If `a`
   has no `inner`, then that is the error, and not `again`. *)
let same_binding { pairs; of_module_type; defined_as } wanted found =
  let same_module a b =
    same_module (follow_alias defined_as a) (follow_alias defined_as b)
  in
  let matched_with wanted =
    pairs
    |> List.find_map (fun { declared; other; _ } ->
        if declared == wanted then Some other else None)
  in
  let is_declared wanted =
    List.exists
      (fun ({ declared; _ } : paired) -> declared == wanted)
      of_module_type
  in
  match wanted with
  | Known (Plain wanted_module) -> (
      match matched_with wanted_module with
      | Some other -> same_module (Known (Plain other)) found
      | None -> is_declared wanted_module || same_module wanted found)
  | Known (Functor _) | Unknown | Not_implemented _ -> same_module wanted found

let match_binding compared span ~path implementation unmatched name wanted =
  let found = find_module name implementation in
  let name = written_path path name in
  match found with
  | None -> { unmatched with missing = name :: unmatched.missing }
  | Some found when same_binding compared wanted found -> unmatched
  | Some _ ->
      let diagnostic = not_the_same ~what:"module" name span in
      { unmatched with differing = diagnostic :: unmatched.differing }

let name_difference path wanted found =
  let only_in a b =
    Names.bindings a
    |> List.find_opt (fun (name, _) -> not (Names.mem name b))
    |> Option.map (fun (name, _) -> written_path path name)
  in
  match (only_in wanted found, only_in found wanted) with
  | Some name, _ -> Some (Not_in_module name)
  | None, Some name -> Some (Only_in_module name)
  | None, None -> None

let entity_difference path name (wanted : entity entry) found =
  let name = written_path path name in
  match (wanted, found) with
  | Known wanted, Known found when wanted.kind <> found.kind ->
      Some (Kind { name; wanted = wanted.kind; found = found.kind })
  | Known { kind = Type; completeness = wanted; _ }, Known { completeness; _ }
    when wanted <> completeness ->
      Some (Abstract_in_one name)
  | (Known _ | Unknown | Not_implemented _), _ -> None

(* The first of the names in both that [difference] finds something for. *)
let first_difference difference wanted found =
  Names.bindings wanted
  |> List.find_map (fun (name, wanted) ->
      Names.find_opt name found |> Option.and_then (difference name wanted))

(* How two module types differ, by name. Each has to have all that the other has,
   as in OCaml. For

     module type In { int f(); }
     module type In { int f(); int more(); }

   a module with only an `f` is an `In` for the first, and not for the second. So
   neither can stand for the other.

   They can use what is declared around them, so [compared] has that too. *)
let rec module_type_difference compared wanted found =
  let pairs = pair_with wanted found in
  let compared =
    {
      compared with
      pairs = pairs @ compared.pairs;
      of_module_type = pair_with wanted wanted @ compared.of_module_type;
    }
  in
  List.find_map (fun pair -> pair_difference compared pair) pairs

and pair_difference compared { path; declared = wanted; other = found } =
  let is_declared module_ name =
    String.Set.mem name module_.undefined_modules
  in
  let module_ name wanted_entry found_entry =
    match (is_declared wanted name, is_declared found name) with
    | true, true -> None
    | false, false when same_binding compared wanted_entry found_entry -> None
    | true, false | false, true | false, false ->
        Some (Another_module (written_path path name))
  in
  let module_type name wanted found =
    match (wanted, found) with
    | Known a, Known b when a != b ->
        module_type_difference compared a b
        |> Option.map (inside_module_type (written_path path name))
    | (Known _ | Unknown | Not_implemented _), _ -> None
  in
  [
    (fun () -> name_difference path wanted.entities found.entities);
    (fun () -> name_difference path wanted.modules found.modules);
    (fun () -> name_difference path wanted.module_types found.module_types);
    (fun () ->
      first_difference (entity_difference path) wanted.entities found.entities);
    (fun () -> first_difference module_ wanted.modules found.modules);
    (fun () ->
      first_difference module_type wanted.module_types found.module_types);
  ]
  |> List.find_map (fun difference -> difference ())

let match_module_type compared span ~path implementation unmatched name wanted =
  let found = find_module_type name implementation in
  let name = written_path path name in
  match (wanted, found) with
  | _, None -> { unmatched with missing = name :: unmatched.missing }
  | Known wanted, Some (Known found) when wanted != found -> (
      match module_type_difference compared wanted found with
      | None -> unmatched
      | Some difference ->
          let diagnostic = module_type_not_the_same name difference span in
          { unmatched with differing = diagnostic :: unmatched.differing })
  | (Known _ | Unknown | Not_implemented _), Some _ -> unmatched

let match_names span compared { path; declared; other } unmatched =
  let each match_ names unmatched =
    Names.fold
      (fun name entry unmatched -> match_ span ~path other unmatched name entry)
      names unmatched
  in
  (* Those that are declared by their module type are paired. *)
  let by_type, by_binding =
    Names.partition
      (fun name _ -> String.Set.mem name declared.undefined_modules)
      declared.modules
  in
  unmatched
  |> each match_entity declared.entities
  |> each match_module by_type
  |> each (match_binding compared) by_binding
  |> each (match_module_type compared) declared.module_types

let unmatched span ~definitions base implementation =
  let { missing; differing } =
    let pairs = pair_with base implementation in
    let compared =
      { pairs; of_module_type = pair_with base base; defined_as = definitions }
    in
    pairs
    |> List.fold ~init:{ missing = []; differing = [] } (fun unmatched pair ->
        match_names span compared pair unmatched)
  in
  match List.rev missing with
  | [] -> differing
  | missing -> not_all_declared missing span :: differing

let ascribe decl ~name ~at base implementation st =
  match unmatched at ~definitions:st.definitions base implementation with
  | _ :: _ as unmatched ->
      (Unknown, List.fold ~init:st (Fun.flip report) unmatched)
  | [] ->
      let owner = Symbol.Owner.inside st.owner name in
      let result, st = instantiate base ~owner st in
      ( Known (Plain result),
        write_down decl (Ascribed { base; result; implementation; at }) st )

(* A module that is only declared, by its module type. *)
let declare_module decl ~name ~span base st =
  match st.place with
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

let bind_awaited name { declared_as; aliases } =
  bind_modules (Names.add name declared_as aliases)

(* In the `.clm`, the name is the module that it is defined as, and an alias of it
   in the interface is too:

     lib.clmi    module s : Shape;
                 module again = s;
     lib.clm     module s = shape;       `s` and `again` are `shape`

   After a mistake they are what the interface declares, so that their uses are
   not reported too. *)
let define_module ~name ~(span : Source.Span.t) ~at ~awaited entry st =
  let st =
    {
      st with
      awaited_modules = Names.remove name st.awaited_modules;
      declared_modules = Names.add name span st.declared_modules;
    }
  in
  match (awaited.declared_as, entry, at) with
  | Known (Plain declared), Known implementation, Some at -> (
      match
        unmatched at ~definitions:st.definitions declared implementation
      with
      | [] ->
          let definitions =
            pair_with declared implementation
            |> List.fold ~init:st.definitions
                 (fun definitions ({ declared; other; _ } : paired) ->
                   add_made ~from:declared ~into:other definitions)
          in
          let aliases = Names.map (follow_alias definitions) awaited.aliases in
          { st with definitions }
          |> bind_awaited name
               { declared_as = Known (Plain implementation); aliases }
          |> write_down_at span (Defined { declared; implementation; at })
      | unmatched ->
          List.fold
            ~init:(bind_awaited name awaited st)
            (Fun.flip report) unmatched)
  | _ -> bind_awaited name awaited st

let completeness_of entry decl =
  match (entry, Module_decl.form decl) with
  | Known (Plain _), Some Module_declared -> Needs_definition
  | (Known (Plain _ | Functor _) | Unknown | Not_implemented _), _ -> Complete

let add_or_define_module decl entry st =
  let awaited (name, span) =
    Names.find_opt name st.awaited_modules
    |> Option.map (fun awaited -> (name, span, awaited))
  in
  match declared_name (Module_decl.name decl) |> Option.and_then awaited with
  | Some (name, span, awaited) -> (
      let define = define_module ~name ~span ~awaited in
      match (entry, Module_decl.form decl) with
      | _, Some (Module_bound expr) ->
          let entry, st = without_functor expr (entry, st) in
          define ~at:(module_expr_span expr) entry st
      | Known (Functor _), _ ->
          st
          |> report (functor_not_applied name span)
          |> define ~at:None Unknown
      | Known (Plain _), _ -> failwith "a module that is bound to nothing"
      | (Unknown | Not_implemented _), _ -> define ~at:None Unknown st)
  | None ->
      let completeness = completeness_of entry decl in
      add_module (Module_decl.name decl) entry ~completeness st

let start ~place ~owner ~origin ~first_named module_ =
  {
    module_;
    first_index = module_.next_index;
    place;
    owner;
    origin;
    declared = Names.empty;
    declared_modules = Names.empty;
    declared_module_types = Names.empty;
    interface_modules = Names.empty;
    awaited_modules = Names.empty;
    definitions = Instance_id.Map.empty;
    first_named;
    diagnostics = [];
  }

(* A module type, the parameters of a functor and the body of one are read as a
   file is, with what is [around] them. What is in them has symbols of the file,
   and none that another has: the numbering goes on from the file's, and the
   file's goes on from there.

     [inside]       a new module, with the file around it
     [after]        the file again, once [inner] has been read
     [contents]     what was read, without a link to the file. [Interface] puts
                    it back with [within] *)

let inside span st =
  let { id; next_index; written; _ } = st.module_ in
  {
    (empty id) with
    next_index;
    written;
    bodies = Written_in { origin = st.origin; span };
    around = Some st.module_;
  }

let after inner st =
  let { next_index; written; _ } = inner.module_ in
  {
    st with
    module_ = { st.module_ with next_index; written };
    diagnostics = inner.diagnostics @ st.diagnostics;
  }

let contents inner =
  { inner.module_ with around = None; written = Offsets.empty }

(* A function declared without a body is completed by its definition in
   whichever order the two come. *)
let definitions_owed st =
  let st =
    Names.fold
      (fun name awaited st ->
        report (module_not_defined name) st |> bind_awaited name awaited)
      st.awaited_modules st
  in
  Names.fold
    (fun name (entry : entity entry) st ->
      match entry with
      | Known { kind; completeness = Needs_definition; _ } -> (
          match Names.find_opt name st.declared with
          | None -> report (interface_not_satisfied name kind) st
          | Some { span; _ } -> report (never_defined name span) st)
      | Known { completeness = Complete; _ } | Unknown | Not_implemented _ -> st)
    st.module_.entities st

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
let rec declarations include_ ~place ~(owner : Symbol.Owner.t) ~origin
    ~first_named module_ decls =
  start ~place ~owner ~origin ~first_named module_ |> read include_ decls

and read include_ decls st =
  let st = List.fold ~init:st declaration decls in
  List.fold ~init:st (in_order include_) decls

and in_order include_ st = function
  | Decl_module decl ->
      let entry, st = module_ include_ decl st in
      add_or_define_module decl entry st
  | Decl_module_type decl ->
      let entry, st =
        module_type include_ (Module_type_decl.module_type decl) st
      in
      add_module_type (Module_type_decl.name decl) entry st
  | Decl_using decl -> use decl st
  | Decl_fn _ | Decl_var _ | Decl_type _ | Decl_static_assert _ | Decl_macro _
  | Decl_attr _ | Decl_error _ ->
      st

and module_ include_ decl st =
  let not_implemented what = (Unknown, not_implemented_node decl what st) in
  match (Module_decl.ascription decl, Module_decl.form decl) with
  | _, Some (Module_with_body _) -> not_implemented "nested modules are"
  | _, Some (Functor_declared _) ->
      not_implemented "functors without a body are"
  | Some _, Some (Functor_with_body _) ->
      not_implemented "a module type for what a functor makes is"
  | None, Some (Functor_with_body { params; body }) -> (
      match (st.place, st.owner, declared_name (Module_decl.name decl)) with
      | (Interface | Module_type), _, _ ->
          not_implemented "functors in an interface or a module type are"
      | Implementation, (Functor _ | Parameter _ | Module _ | Module_type), _ ->
          not_implemented "functors in a functor are"
      | Implementation, File, Some (name, _) ->
          functor_ include_ decl ~name ~params ~body st
      | Implementation, File, None -> (Unknown, st))
  | Some ascription, Some (Module_bound expr) ->
      let base, st =
        module_type include_ (Module_ascription.module_type ascription) st
      in
      let implementation, st =
        bound include_ decl expr st |> without_functor expr
      in
      ascribed decl expr base implementation st
  | None, Some (Module_bound expr) -> bound include_ decl expr st
  | Some ascription, Some Module_declared -> (
      let base, st =
        module_type include_ (Module_ascription.module_type ascription) st
      in
      match (base, declared_name (Module_decl.name decl)) with
      | Known base, Some (name, span) -> declare_module decl ~name ~span base st
      | _ -> (Unknown, st))
  | None, Some Module_declared | _, None -> (Unknown, st)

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
    declarations_inside include_ ~place:Module_type ~owner:Module_type span
      (Mt_body.decls node) st
  in
  let contents = contents inner in
  (Known contents, after inner st |> write_down node (Body contents))

and declarations_inside include_ ~place ~(owner : Symbol.Owner.t) span decls st
    =
  let first_named = either_named (first_named decls) st.first_named in
  declarations include_ ~place ~owner ~origin:st.origin ~first_named
    (inside span st) decls

(* The parameters are a module of their own, between the file and the body:

     module cell(elem : Ord) {        file         Ord
         type Cell = elem::Key*;        parameters   elem, an instance of Ord
     }                                    body         Cell

   So the body can use `elem`, and it is not among what `cell` declares. *)
and functor_ include_ decl ~name ~params ~body st =
  match (span decl, span body) with
  | Some whole, Some span ->
      let parameters =
        inside whole st
        |> start ~place:Implementation ~owner:(Parameter []) ~origin:st.origin
             ~first_named:st.first_named
      in
      let parameters = List.fold ~init:parameters (parameter include_) params in
      let owner : Symbol.Owner.t = Functor { name; path = [] } in
      let inner =
        declarations_inside include_ ~place:Implementation ~owner span
          (Module_body.decls body) parameters
        |> definitions_owed
      in
      let result = contents inner in
      let written =
        Functor_body
          { owner; parameters = contents parameters; contents = result }
      in
      ( Known (Functor result),
        after (after inner parameters) st |> write_down decl written )
  | _ -> (Unknown, st)

(* Each parameter is seen by the module types of those after it. *)
and parameter include_ st param =
  let base, st = module_type include_ (Functor_param.module_type param) st in
  let token = Functor_param.name param in
  match (base, declared_name token) with
  | Known base, Some (name, _) ->
      let before = contents st in
      let owner = Symbol.Owner.inside st.owner name in
      let result, st = instantiate base ~owner st in
      write_down param (Parameter { before; base; result }) st
      |> add_module token (Known (Plain result)) ~completeness:Complete
  | _ -> add_module token Unknown ~completeness:Complete st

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

let result st = (st.module_, List.rev st.diagnostics)

let of_interface id ~include_ file =
  let decls = File.decls file in
  declarations include_ ~place:Interface ~owner:File ~origin:Interface
    ~first_named:(first_named decls) (empty id) decls
  |> result

(* The modules that [interface] only declares, each with its aliases. *)
let awaited_modules interface =
  let is_declared name _ = String.Set.mem name interface.undefined_modules in
  let declared, bound = Names.partition is_declared interface.modules in
  let names_of_instances =
    Names.fold
      (fun name entry names ->
        match entry with
        | Known (Plain module_) ->
            pair_with module_ module_
            |> List.fold ~init:names (fun names ({ declared; _ } : paired) ->
                match declared.bodies with
                | Instance { instance; _ } ->
                    Instance_id.Map.add instance name names
                | Of_file | Written_in _ -> names)
        | Known (Functor _) | Unknown | Not_implemented _ -> names)
      declared Instance_id.Map.empty
  in
  let alias_of = function
    | Known (Plain { bodies = Instance { instance; _ }; _ }) ->
        Instance_id.Map.find_opt instance names_of_instances
    | Known (Plain _ | Functor _) | Unknown | Not_implemented _ -> None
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
  Names.map (fun declared_as -> { declared_as; aliases = Names.empty }) declared
  |> Names.fold add_alias bound

(* The names of the interface are there from the start, but for the modules that
   it only declares and their aliases:

     lib.clmi    module type Shape { int sides(); }
                 module s : Shape;
     lib.clm     module again = s;                       error: `s` is below
                 module s = #include "shape";            now `s` is `shape`  *)
let of_implementation id ~interface ~include_ file =
  let decls = File.decls file in
  let interface = Option.value interface ~default:(empty id) in
  let awaited_modules = awaited_modules interface in
  let is_awaited =
    Names.fold
      (fun name { aliases; _ } names ->
        Names.fold (fun alias _ -> String.Set.add alias) aliases names
        |> String.Set.add name)
      awaited_modules String.Set.empty
  in
  let module_ =
    {
      interface with
      modules =
        Names.filter
          (fun name _ -> not (String.Set.mem name is_awaited))
          interface.modules;
      undefined_modules = String.Set.empty;
      used = nothing_used;
      written = Offsets.empty;
    }
  in
  {
    (start ~place:Implementation ~owner:File ~origin:Implementation
       ~first_named:(first_named decls) module_)
    with
    interface_modules = interface.modules;
    awaited_modules;
  }
  |> read include_ decls |> definitions_owed |> result
