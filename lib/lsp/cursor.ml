open Ast

type subject =
  | Symbol of Symbol.t
  | Module of Modules.t
  | Functor of Symbol.Application.functor_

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

let is_in_ascription decl token =
  Module_decl.ascription decl
  |> Option.exists (fun ascription -> is_in ascription token)

(* The names that [token] sees in the functor [decl]: those of the body, for the
   module type of a parameter the parameters before it, and for the module type
   of the functor all of its parameters. *)
let names_in_functor functors decl token =
  let is_it ({ syntax; _ } : Modules.functor_) =
    Option.equal Source.Span.equal (span syntax) (span decl)
  in
  List.find_opt is_it functors
  |> Option.and_then
       (fun ({ parameters; seen_by_ascription; body; _ } : Modules.functor_) ->
         let of_parameter ({ syntax; seen; _ } : Modules.parameter) =
           if is_in syntax token then Some seen else None
         in
         let is_in_body =
           match Module_decl.form decl with
           | Some (Functor_with_body { body; _ }) -> is_in body token
           | Some
               ( Functor_declared _ | Module_with_body _ | Module_bound _
               | Module_declared )
           | None ->
               false
         in
         match (List.find_map of_parameter parameters, body) with
         | Some seen, _ -> Some seen
         | None, Some { names; _ } when is_in_body -> Some names
         | None, _ when is_in_ascription decl token -> Some seen_by_ascription
         | None, _ -> None)

(* The names that the token sees: those of the file, or of the functor that it
   is written in.

     module elem = #include "int_ord";
     module cell(elem : Ord) {
         type Cell = elem::Key*;          `elem` is the parameter
     } *)
let names_at (analysis : Driver.analysis) (at : Cst.Node.token) =
  let { names = file; tree; _ } : Driver.file = analysis.root in
  let functors = Modules.written_functors (File.decls tree) file in
  Cst.Node.token_ancestors at
  |> List.filter_map Ast.decl
  |> List.find_map (function
    | Decl_module decl -> names_in_functor functors decl at.token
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

(* Whether [path] names a module or a functor, as each of the three in
   `module b = coll::cell(int_ord);` and `module c = b;` does. *)
let is_of_module path =
  match List.find_map Ast.module_expr (Cst.Node.ancestors path) with
  | Some (Me_path _ | Me_apply _) -> true
  | Some (Me_macro _ | Me_switch _ | Me_error _) | None -> false

let subject_of_module : Modules.module_ -> subject = function
  | Plain module_ -> Module module_
  | Functor { functor_; _ } -> Functor functor_

(* Every name in a path but the last is a module, and in a module expression the
   last is one too. *)
let in_path (analysis : Driver.analysis) (at : Cst.Node.token) path =
  let is_at_cursor ((name : Token.t), _) =
    Source.Span.equal name.span at.token.span
  in
  let names = names_at analysis at in
  let is_last =
    match List.rev (Path.segments path) with
    | last :: _ -> Source.Span.equal last.span at.token.span
    | [] -> false
  in
  match Modules.modules_along path names |> List.find_opt is_at_cursor with
  | Some (_, module_) when (not is_last) || is_of_module at.owner ->
      Some (subject_of_module module_)
  | Some _ | None ->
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
