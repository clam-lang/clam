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

type t = { span : Source.Span.t; kind : kind; site : Named.site }

(* The kinds of the parameters and the types that the root declares, by where
   the name of each starts. The check keeps a parameter as it keeps a variable,
   and says nothing of a type that a function declares, so both are taken from
   the syntax. *)
let declared_in_syntax (analysis : Driver.analysis) =
  let add kind declared (token : Token.t) =
    Source.Offset.Map.add token.span.start kind declared
  in
  let add_names declared = function
    | Decl_fn decl ->
        Fn_decl.params decl |> List.filter_map Param.name
        |> List.fold_left (add Parameter) declared
    | Decl_type decl ->
        Type_def.name decl
        |> Option.fold ~none:declared ~some:(add Type declared)
    | Decl_var _ | Decl_static_assert _ | Decl_macro _ | Decl_attr _
    | Decl_module _ | Decl_module_type _ | Decl_using _ | Decl_error _ ->
        declared
  in
  Ast.find_all decl (Ast.syntax analysis.root.tree)
  |> List.fold_left add_names Source.Offset.Map.empty

let of_constant : Interface.constant -> kind = function
  | Enumerator _ -> Enumerator
  | Integer_constant _ | Floating_constant _ | Bool_constant _ | Enum_constant _
  | C_string _ | Null ->
      Constant

let of_value ({ kind; _ } : Interface.value) =
  match kind with
  | Function _ -> Function
  | Variable _ | Expression _ -> Variable
  | Constant constant -> of_constant constant

let of_symbol_in_root (analysis : Driver.analysis) declared symbol =
  let of_declaration =
    Named.places (Lazy.force analysis.root.named) (Symbol symbol)
    |> List.find_map (fun ({ span; _ } : Named.place) ->
        Source.Offset.Map.find_opt span.start declared)
  in
  match (of_declaration, Symbol.Map.find_opt symbol analysis.constants) with
  | Some kind, _ -> Some kind
  | None, Some constant -> Some (of_constant constant)
  | None, None ->
      if Symbol.Map.mem symbol analysis.locals then Some Variable else None

let of_symbol (analysis : Driver.analysis) declared symbol =
  let { Interface.values; types; _ } = analysis.types in
  match Symbol.Map.find_opt symbol values with
  | Some value -> Some (of_value value)
  | None when Symbol.Map.mem symbol types -> Some Type
  | None -> of_symbol_in_root analysis declared symbol

let of_referent analysis declared : Named.referent -> kind option = function
  | Symbol symbol -> of_symbol analysis declared symbol
  | Module _ -> Some Module
  | Functor _ -> Some Functor
  | Module_type _ -> Some Module_type
  | Member _ -> Some Member

(* A name that stands for several things is there once for each, one after the
   other. They become one, with the kind that all of them have. *)
let join_same_span names =
  let add ((span, kind, site) as name) = function
    | (next, next_kind, _) :: rest when Source.Span.equal span next ->
        let kind = if Option.equal ( = ) kind next_kind then kind else None in
        (span, kind, site) :: rest
    | names -> name :: names
  in
  List.fold_right add names []

let in_file workspace path =
  match Workspace.analysis workspace path with
  | Error (_ : Driver.failure) -> []
  | Ok analysis ->
      let declared = declared_in_syntax analysis in
      Name.all analysis
      |> List.map
           (fun
             ({ name = { span; referent; site; _ }; _ } : Name.spelled_name) ->
             (span, of_referent analysis declared referent, site))
      |> join_same_span
      |> List.filter_map (fun (span, kind, site) ->
          Option.map (fun kind -> { span; kind; site }) kind)
