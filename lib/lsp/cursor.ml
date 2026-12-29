open Ast

type subject = Symbol of Symbol.t | Module of Modules.t
type t = { span : Source.Span.t; subject : subject }

let known : _ Modules.entry option -> _ = function
  | Some (Known known) -> Some known
  | Some (Unknown | Not_implemented _) | None -> None

let find_module (token : Token.t) names =
  Token.name token
  |> Option.and_then (fun name -> Modules.find_module name names |> known)
  |> Option.and_then (function
    | Modules.Plain module_ -> Some module_
    | Functor _ -> None)

let is_in node (token : Token.t) =
  span node
  |> Option.exists (fun ({ start; stop } : Source.Span.t) ->
      start <= token.span.start && token.span.stop <= stop)

(* The names that [token] sees in the functor [decl]: those of the body, or for
   the module type of a parameter, the parameters before it. *)
let names_in_functor file decl token =
  match Module_decl.form decl with
  | Some (Functor_with_body { body; _ }) when is_in body token ->
      Modules.in_functor decl file
      |> Option.map (fun ({ names; _ } : Modules.functor_body) -> names)
  | Some (Functor_with_body { params; _ }) -> (
      let written param =
        span param
        |> Option.and_then (fun ({ start; _ } : Source.Span.t) ->
            Modules.written ~start file)
      in
      match
        List.find_opt (fun param -> is_in param token) params
        |> Option.and_then written
      with
      | Some (Parameter { before; _ }) ->
          Some (Modules.within ~around:file before)
      | Some
          ( Body _ | Refined _ | Ascribed _ | Declared _ | Defined _
          | Functor_body _ )
      | None ->
          None)
  | Some
      ( Functor_declared _ | Module_with_body _ | Module_bound _
      | Module_declared )
  | None ->
      None

(* The names that the token sees: those of the file, or of the functor that it
   is written in.

     module elem = #include "int_ord";
     module cell(elem : Ord) {
         type Cell = elem::Key*;          `elem` is the parameter
     } *)
let names_at (analysis : Driver.analysis) (at : Cst.Node.token) =
  let file = analysis.root.names in
  Cst.Node.token_ancestors at
  |> List.filter_map Ast.decl
  |> List.find_map (function
    | Decl_module decl -> names_in_functor file decl at.token
    | Decl_type _ | Decl_var _ | Decl_fn _ | Decl_static_assert _ | Decl_macro _
    | Decl_attr _ | Decl_module_type _ | Decl_using _ | Decl_error _ ->
        None)
  |> Option.value ~default:file

let declared_at_top (analysis : Driver.analysis) (token : Token.t) =
  Declarations.in_file analysis.root
  |> List.find_map (fun (symbol, (declared : Token.t)) ->
      if Source.Span.equal declared.span token.span then Some symbol else None)

(* The symbol that the token declares, if it is the name in a declaration. *)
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

(* What a whole path stands for, as `sum` in `shape::sum` does. [Resolve] has
   the paths in functions and initializers, by where they start. A path that it
   does not have can be a type in a declaration at the top level. *)
let whole_path (analysis : Driver.analysis) names (path : Cst.Node.t) =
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
      |> Option.and_then (type_at_top names)

(* Every name in a path but the last is a module. *)
let in_path (analysis : Driver.analysis) (at : Cst.Node.token) path =
  let is_at_cursor ((name : Token.t), _) =
    Source.Span.equal name.span at.token.span
  in
  let names = names_at analysis at in
  match Modules.modules_along path names |> List.find_opt is_at_cursor with
  | Some (_, module_) -> Some (Module module_)
  | None ->
      whole_path analysis names at.owner
      |> Option.map (fun symbol -> Symbol symbol)

(* The module that a declaration names, with the cursor anywhere in it. *)
let in_module_declaration (analysis : Driver.analysis) at =
  match List.find_map Ast.decl (Cst.Node.token_ancestors at) with
  | Some (Decl_module decl) ->
      Module_decl.name decl
      |> Option.and_then (fun name -> find_module name (names_at analysis at))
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
      match Ast.path at.owner |> Option.and_then (in_path analysis at) with
      | Some subject -> Some subject
      | None -> in_module_declaration analysis at)

(* What the token that has the byte at [offset] in it stands for. *)
let covering (analysis : Driver.analysis) offset =
  Cst.Node.token_at_offset offset (Ast.syntax analysis.root.tree)
  |> Option.and_then (fun (at : Cst.Node.token) ->
      subject analysis at
      |> Option.map (fun subject -> { span = at.token.span; subject }))

let at analysis offset =
  match covering analysis offset with
  | Some found -> Some found
  | None -> if offset > 0 then covering analysis (offset - 1) else None
