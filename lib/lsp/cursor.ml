open Ast

type subject = Symbol of Symbol.t | Module of Modules.t
type t = { span : Source.Span.t; subject : subject }

let known : _ Modules.entry option -> _ = function
  | Some (Known known) -> Some known
  | Some (Unknown | Not_implemented _) | None -> None

let find_module (token : Token.t) names =
  Token.name token
  |> Option.and_then (fun name -> Modules.find_module name names |> known)

let declared_at_top (analysis : Driver.analysis) (token : Token.t) =
  Declarations.in_file analysis.root
  |> List.find_map (fun (symbol, (declared : Token.t)) ->
      if Source.Span.equal declared.span token.span then Some symbol else None)

let declared analysis token =
  match Resolve.definition token analysis.Driver.uses with
  | Some symbol -> Some symbol
  | None -> declared_at_top analysis token

(* The types in declarations at the top level are not in what [Resolve] gives. *)
let type_at_top names specifier =
  let entity =
    match specifier with
    | Spec_name name ->
        Ty_name.path name |> Option.map (fun path -> Modules.lookup path names)
    | Spec_tag tag -> Some (Modules.lookup_tag tag names)
    | Spec_basic _ | Spec_struct _ | Spec_enum _ | Spec_enum_union _
    | Spec_typeof _ | Spec_error _ ->
        None
  in
  match entity with
  | Some (Ok (Some { symbol; _ })) -> Some symbol
  | Some (Ok None | Error _) | None -> None

let is_block node =
  match Ast.stmt node with
  | Some (Stmt_block _) -> true
  | Some _ | None -> false

let whole_path (analysis : Driver.analysis) (path : Cst.Node.t) =
  let used =
    Cst.Node.span path
    |> Option.and_then (fun (span : Source.Span.t) ->
        Resolve.use_at span.start analysis.uses)
  in
  match used with
  | Some symbol -> Some symbol
  | None when List.exists is_block (Cst.Node.ancestors path) -> None
  | None ->
      Cst.Node.parent path
      |> Option.and_then Ast.specifier
      |> Option.and_then (type_at_top analysis.root.names)

(* Every name in a path but the last is a module. *)
let in_path (analysis : Driver.analysis) (at : Cst.Node.token) =
  let names =
    Cst.Node.tokens at.owner
    |> List.map (fun (t : Cst.Node.token) -> t.token)
    |> List.filter (fun token -> Option.is_some (Token.name token))
  in
  let rec find names = function
    | [] -> None
    | [ _ ] ->
        whole_path analysis at.owner |> Option.map (fun symbol -> Symbol symbol)
    | name :: rest -> (
        match find_module name names with
        | Some module_ when Source.Span.equal name.span at.token.span ->
            Some (Module module_)
        | Some module_ -> find module_ rest
        | None -> None)
  in
  find analysis.root.names names

(* The module that a declaration names, with the cursor anywhere in it. *)
let in_module_declaration (analysis : Driver.analysis) at =
  match List.find_map Ast.decl (Cst.Node.token_ancestors at) with
  | Some (Decl_module decl) ->
      Module_decl.name decl
      |> Option.and_then (fun name -> find_module name analysis.root.names)
      |> Option.map (fun module_ -> Module module_)
  | Some
      ( Decl_type _ | Decl_var _ | Decl_fn _ | Decl_static_assert _
      | Decl_macro _ | Decl_attr _ | Decl_module_type _ | Decl_using _
      | Decl_error _ )
  | None ->
      None

let subject analysis (at : Cst.Node.token) =
  match declared analysis at.token with
  | Some symbol -> Some (Symbol symbol)
  | None -> (
      match Cst.Node.kind at.owner with
      | Path -> in_path analysis at
      | _ -> in_module_declaration analysis at)

let covering (analysis : Driver.analysis) offset =
  Cst.Node.token_at_offset offset (Ast.syntax analysis.root.tree)
  |> Option.and_then (fun (at : Cst.Node.token) ->
      subject analysis at
      |> Option.map (fun subject -> { span = at.token.span; subject }))

let at analysis offset =
  match covering analysis offset with
  | Some found -> Some found
  | None -> if offset > 0 then covering analysis (offset - 1) else None
