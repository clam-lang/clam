open Ast

type kind =
  | Module
  | Functor
  | Module_type
  | Type
  | Function
  | Parameter
  | Variable
  | Constant
  | Enumerator
  | Member

type modifier = Readonly | Abstract | In_system_header

type t = {
  span : Source.Span.t;
  kind : kind;
  modifiers : modifier list;
  site : Named.site;
}

(* What a referent is, which is the same for each of its names. *)
type description = { kind : kind; modifiers : modifier list }

(* What the syntax says of a name that the root declares. *)
type declaration = Parameter_name | Type_name

(* The parameters and the types that the root declares, by where the name of each
   starts. The check keeps a parameter as it keeps a variable, and says nothing
   of a type that a function declares, so both are taken from the syntax. *)
let declared_in_syntax (analysis : Driver.analysis) =
  let add declaration declared (token : Token.t) =
    Source.Offset.Map.add token.span.start declaration declared
  in
  let add_names declared = function
    | Decl_fn decl ->
        Fn_decl.params decl |> List.filter_map Param.name
        |> List.fold_left (add Parameter_name) declared
    | Decl_type decl ->
        Type_def.name decl
        |> Option.fold ~none:declared ~some:(add Type_name declared)
    | Decl_var _ | Decl_static_assert _ | Decl_macro _ | Decl_attr _
    | Decl_module _ | Decl_module_type _ | Decl_using _ | Decl_error _ ->
        declared
  in
  Ast.find_all decl (Ast.syntax analysis.root.tree)
  |> List.fold_left add_names Source.Offset.Map.empty

let plain kind = { kind; modifiers = [] }

(* A variable, a parameter or a member, which is read-only if its own place is
   `const`: `int* const p`, and not `const int* p`. *)
let of_place kind ({ access; _ } : Ty.slot) =
  match access.constness with
  | Const -> { kind; modifiers = [ Readonly ] }
  | Mutable -> plain kind

let of_constant (constant : Interface.constant) =
  let kind =
    match constant with
    | Enumerator _ -> Enumerator
    | Integer_constant _ | Floating_constant _ | Bool_constant _
    | Enum_constant _ | C_string _ | Null ->
        Constant
  in
  { kind; modifiers = [ Readonly ] }

let of_value ({ kind; _ } : Interface.value) =
  match kind with
  | Function _ -> plain Function
  | Variable slot | Expression { slot; _ } -> of_place Variable slot
  | Constant constant -> of_constant constant

(* A type that stands for another abstract type, as `type Key = elem::Key;`, is
   not abstract itself. *)
let of_type symbol ({ ty; _ } : Ty.slot) =
  match ty with
  | Abstract abstract when Symbol.equal abstract symbol ->
      { kind = Type; modifiers = [ Abstract ] }
  | Abstract _ | Struct _ | Union _ | Enum_union _ | Enum _ | Integer _
  | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr | Array _
  | Slice _ | Function _ | Error ->
      plain Type

let of_local kind (analysis : Driver.analysis) symbol =
  Symbol.Map.find_opt symbol analysis.locals
  |> Option.fold ~none:(plain kind) ~some:(of_place kind)

let of_symbol_in_root (analysis : Driver.analysis) declared symbol =
  let declaration =
    Named.places (Lazy.force analysis.root.named) (Symbol symbol)
    |> List.find_map (fun ({ span; _ } : Named.place) ->
        Source.Offset.Map.find_opt span.start declared)
  in
  match (declaration, Symbol.Map.find_opt symbol analysis.constants) with
  | _, Some constant -> Some (of_constant constant)
  | Some Parameter_name, None -> Some (of_local Parameter analysis symbol)
  | Some Type_name, None -> Some (plain Type)
  | None, None ->
      if Symbol.Map.mem symbol analysis.locals then
        Some (of_local Variable analysis symbol)
      else None

let in_system_header workspace (analysis : Driver.analysis) symbol =
  Symbol.Map.find_opt symbol analysis.header_places
  |> Option.exists (fun ({ declared; _ } : C_headers.places) ->
      Workspace.is_system_header workspace declared.file)

let of_symbol workspace (analysis : Driver.analysis) declared symbol =
  let { Interface.values; types; _ } = analysis.types in
  let description =
    match
      (Symbol.Map.find_opt symbol values, Symbol.Map.find_opt symbol types)
    with
    | Some value, _ -> Some (of_value value)
    | None, Some slot -> Some (of_type symbol slot)
    | None, None -> of_symbol_in_root analysis declared symbol
  in
  Option.map
    (fun { kind; modifiers } ->
      if in_system_header workspace analysis symbol then
        { kind; modifiers = In_system_header :: modifiers }
      else { kind; modifiers })
    description

let of_member (analysis : Driver.analysis) ({ body_id; index } : Named.member) =
  let member =
    if Ty.Body_id.Map.mem body_id analysis.structs then
      Ty.member_at analysis.structs body_id index
    else None
  in
  Option.fold ~none:(plain Member)
    ~some:(fun ({ slot; _ } : Ty.member) -> of_place Member slot)
    member

let of_referent workspace analysis declared :
    Named.referent -> description option = function
  | Symbol symbol -> of_symbol workspace analysis declared symbol
  | Module _ -> Some (plain Module)
  | Functor _ -> Some (plain Functor)
  | Module_type _ -> Some (plain Module_type)
  | Member member -> Some (of_member analysis member)

type described_name = {
  span : Source.Span.t;
  description : description option;  (** [None] if it is not known *)
  site : Named.site;
}

(* A name that stands for several things is there once for each, one after the
   other. They become one, with the description that all of them have. *)
let join_same_span names =
  let add name = function
    | next :: rest when Source.Span.equal name.span next.span ->
        let description =
          if Option.equal ( = ) name.description next.description then
            name.description
          else None
        in
        { name with description } :: rest
    | names -> name :: names
  in
  List.fold_right add names []

let in_file workspace path =
  match Workspace.analysis workspace path with
  | Error (_ : Driver.failure) -> []
  | Ok analysis ->
      let declared = declared_in_syntax analysis in
      let describe
          ({ name = { span; referent; site; _ }; _ } : Name.spelled_name) =
        {
          span;
          description = of_referent workspace analysis declared referent;
          site;
        }
      in
      Name.all analysis |> List.map describe |> join_same_span
      |> List.filter_map (fun { span; description; site } ->
          Option.map
            (fun { kind; modifiers } : t -> { span; kind; modifiers; site })
            description)
