open Ast

type subject =
  | Symbol of Symbol.t
  | Module of { name : string; module_ : Modules.t }
  | Functor of Symbol.Application.functor_
  | Module_type of { name : string; declares : Modules.t }
  | Member of Members.declared

type t = { span : Source.Span.t; subject : subject }

let known : _ Modules.entry option -> _ = function
  | Some (Known known) -> Some known
  | Some (Unknown | Not_implemented _) | None -> None

let find_module (token : Token.t) names =
  Token.name token
  |> Option.and_then (fun name ->
      match Modules.find_module name names |> known with
      | Some (Modules.Plain module_) -> Some (Module { name; module_ })
      | Some (Functor _) | None -> None)

let is_in node (token : Token.t) =
  span node
  |> Option.exists (fun ({ start; stop } : Source.Span.t) ->
      Source.Offset.compare start token.span.start <= 0
      && Source.Offset.compare token.span.stop stop <= 0)

let is_in_ascription decl token =
  Module_decl.ascription decl
  |> Option.exists (fun ascription -> is_in ascription token)

(* The names that [token] sees in the head of a functor: for the module type of a
   parameter the parameters before it, and for the module type of the functor all
   of its parameters. *)
let names_in_head decl token
    ({ parameters; seen_by_ascription; _ } : Modules.functor_) =
  let of_parameter ({ syntax; seen; _ } : Modules.parameter) =
    if is_in syntax token then Some seen else None
  in
  match List.find_map of_parameter parameters with
  | Some seen -> Some seen
  | None ->
      if is_in_ascription decl token then Some seen_by_ascription else None

(* The names that the token sees: those of the file, or of the innermost body that
   it is written in, of a functor or of a module.

     module elem = #include "int_ord";
     module cell(elem : Ord) {
         type Cell = elem::Key*;          `elem` is the parameter
     }
     module counter {
         module elem = #include "long_ord";
         type Key = elem::Key;            `elem` is the one of `counter`
     }

   The declarations that the token is in are found from the token up, and not by
   searching each list of declarations, so that this does not cost more in a
   file with more of them. *)
let names_at (analysis : Driver.analysis) (at : Cst.Node.token) =
  let file = analysis.root.names in
  let token = at.token in
  let rec seen_among enclosing around =
    match enclosing with
    | Decl_module decl :: inner ->
        let seen = Option.value ~default:around (seen_in decl inner around) in
        Module_decl.ascription decl
        |> Option.and_then Module_ascription.module_type
        |> seen_in_module_type inner seen
    | Decl_module_type decl :: inner ->
        seen_in_module_type inner around (Module_type_decl.module_type decl)
    | ( Decl_type _ | Decl_var _ | Decl_fn _ | Decl_static_assert _
      | Decl_macro _ | Decl_attr _ | Decl_using _ | Decl_error _ )
      :: _
    | [] ->
        around
  and seen_in_module_type inner around = function
    | Some (Mt_body body) when is_in body token ->
        Modules.written_body body file
        |> Option.fold ~none:around ~some:(fun declared ->
            seen_among inner (Modules.within ~around declared))
    | Some (Mt_body _ | Mt_with _ | Mt_path _ | Mt_error _) | None -> around
  and seen_in decl inner around =
    match Module_decl.form decl with
    | Some (Module_with_body body) when is_in body token ->
        Modules.written_module decl ~seen:around file
        |> Option.map (fun ({ body; _ } : Modules.module_with_body) ->
            seen_in_body inner body)
    | Some (Functor_with_body { body; _ }) when is_in body token ->
        Modules.written_functor decl ~seen:around file
        |> Option.and_then (fun (functor_ : Modules.functor_) -> functor_.body)
        |> Option.map (seen_in_body inner)
    | Some (Functor_with_body _ | Functor_declared _) ->
        Modules.written_functor decl ~seen:around file
        |> Option.and_then (names_in_head decl token)
    | Some (Module_with_body _ | Module_bound _ | Module_declared) | None ->
        None
  and seen_in_body inner ({ names; decls = _; owner = _ } : Modules.body) =
    seen_among inner names
  in
  let outermost_first =
    List.rev (List.filter_map Ast.decl (Cst.Node.token_ancestors at))
  in
  seen_among outermost_first file

(* What is found once for all the tokens of a request. *)
type found_once = {
  declared_at_top : Symbol.t Source.Offset.Map.t;
      (** the symbol of each name that the root declares outside of functions,
          by the offset where the name starts *)
  bodies : Members.bodies;
}

let found_once (analysis : Driver.analysis) =
  {
    declared_at_top =
      Declarations.in_file analysis.root
      |> List.fold_left
           (fun declared (symbol, (name : Token.t)) ->
             Source.Offset.Map.add name.span.start symbol declared)
           Source.Offset.Map.empty;
    bodies = Members.bodies_of analysis;
  }

(* The symbol that the token declares, if it is the name in a declaration. *)
let declared analysis once (token : Token.t) =
  match Resolve.definition token analysis.Driver.uses with
  | Some symbol -> Some symbol
  | None -> Source.Offset.Map.find_opt token.span.start once.declared_at_top

(* The member that the token is the name of, as `x` in `copy.x`, `.x = 1` and
   `struct { int x; }`. *)
let member (analysis : Driver.analysis) once (at : Cst.Node.token) =
  match
    ( Source.Offset.Map.find_opt at.token.span.start analysis.members,
      Token.name at.token )
  with
  | Some { body_id; member = { index; _ } }, Some name ->
      Some (Member { body_id; index; name })
  | Some _, None | None, _ ->
      Members.declared_by analysis once.bodies at
      |> Option.map (fun declared -> Member declared)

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

(* The module type that a path names, as `Ord` in `module s : Ord<Key = int>;`,
   if the path is one of a module type. *)
let module_type_at names (path : Cst.Node.t) =
  let of_path path =
    let declares = Modules.lookup_module_type path names in
    match (List.rev (Path.segments path), declares) with
    | last :: _, Some declares ->
        Token.name last
        |> Option.map (fun name -> Module_type { name; declares })
    | [], _ | _, None -> None
  in
  match Cst.Node.parent path |> Option.and_then Ast.module_type with
  | Some (Mt_path node) -> Mt_path.path node |> Option.and_then of_path
  | Some (Mt_with node) -> Mt_with.path node |> Option.and_then of_path
  | Some (Mt_body _ | Mt_error _) | None -> None

let subject_of_module (token : Token.t) : Modules.module_ -> subject option =
  function
  | Plain module_ ->
      Token.name token |> Option.map (fun name -> Module { name; module_ })
  | Functor { functor_; _ } -> Some (Functor functor_)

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
      subject_of_module at.token module_
  | Some _ | None -> (
      match module_type_at names at.owner with
      | Some _ as module_type when is_last -> module_type
      | Some _ | None ->
          whole_path analysis names at.owner
          |> Option.map (fun symbol -> Symbol symbol))

(* The name in `module type Ord { ... }`, and the `Key` of `Ord<Key = int>`. *)
let in_module_type (analysis : Driver.analysis) (at : Cst.Node.token) =
  let names = names_at analysis at in
  let is_at_cursor (name : Token.t) =
    Source.Span.equal name.span at.token.span
  in
  let declared decl =
    match Module_type_decl.name decl with
    | Some token when is_at_cursor token ->
        Token.name token
        |> Option.and_then (fun name ->
            Modules.find_module_type name names
            |> known
            |> Option.map (fun declares -> Module_type { name; declares }))
    | Some _ | None -> None
  in
  let given node =
    let is_binding binding =
      Type_binding.name binding |> Option.exists is_at_cursor
    in
    if List.exists is_binding (Mt_with.bindings node) then
      Mt_with.path node
      |> Option.and_then (fun path -> Modules.lookup_module_type path names)
      |> Option.and_then (fun declares ->
          Token.name at.token
          |> Option.and_then (fun name -> Modules.find name declares |> known))
      |> Option.map (fun ({ symbol; _ } : Modules.entity) -> Symbol symbol)
    else None
  in
  let ancestors = Cst.Node.token_ancestors at in
  match
    (List.find_map Ast.decl ancestors, List.find_map Ast.module_type ancestors)
  with
  | Some (Decl_module_type decl), None -> declared decl
  | _, Some (Mt_with node) -> given node
  | _, (Some (Mt_path _ | Mt_body _ | Mt_error _) | None) -> None

let is_in_body decl token =
  match Module_decl.form decl with
  | Some (Module_with_body body | Functor_with_body { body; _ }) ->
      is_in body token
  | Some (Functor_declared _ | Module_bound _ | Module_declared) | None -> false

(* The module that a declaration names, with the cursor anywhere in it but in the
   braces of a body or in its module type. *)
let in_module_declaration (analysis : Driver.analysis) at =
  match List.find_map Ast.decl (Cst.Node.token_ancestors at) with
  | Some (Decl_module decl)
    when not (is_in_body decl at.token || is_in_ascription decl at.token) ->
      Module_decl.name decl
      |> Option.and_then (fun name -> find_module name (names_at analysis at))
  | Some
      ( Decl_module _ | Decl_type _ | Decl_var _ | Decl_fn _
      | Decl_static_assert _ | Decl_macro _ | Decl_attr _ | Decl_module_type _
      | Decl_using _ | Decl_error _ )
  | None ->
      None

let subject analysis once (at : Cst.Node.token) =
  let ways =
    [
      (fun () ->
        declared analysis once at.token
        |> Option.map (fun symbol -> Symbol symbol));
      (fun () -> member analysis once at);
      (fun () -> Ast.path at.owner |> Option.and_then (in_path analysis at));
      (fun () -> in_module_type analysis at);
      (fun () -> in_module_declaration analysis at);
    ]
  in
  List.find_map (fun way -> way ()) ways

(* The token that has the byte at [offset] in it, with what it stands for. *)
let covering (analysis : Driver.analysis) once offset =
  Cst.Node.token_at_offset offset (Ast.syntax analysis.root.tree)
  |> Option.and_then (fun (at : Cst.Node.token) ->
      subject analysis once at |> Option.map (fun subject -> (at, subject)))

let token_at analysis once offset =
  match covering analysis once offset with
  | Some found -> Some found
  | None ->
      if Source.Offset.compare offset Source.Offset.start_of_file > 0 then
        covering analysis once (Source.Offset.add offset (-1))
      else None

let at analysis offset =
  token_at analysis (found_once analysis) offset
  |> Option.map (fun ((at : Cst.Node.token), subject) ->
      { span = at.token.span; subject })

let same_subject a b =
  match (a, b) with
  | Symbol a, Symbol b -> Symbol.equal a b
  | Module a, Module b ->
      Modules.same_module (Known (Plain a.module_)) (Known (Plain b.module_))
  | Functor a, Functor b -> Symbol.Application.equal_functors a b
  | Module_type a, Module_type b ->
      Modules.equal_module_types a.declares b.declares
  | Member a, Member b ->
      Ty.Body_id.equal a.body_id b.body_id && a.index = b.index
  | (Symbol _ | Module _ | Functor _ | Module_type _ | Member _), _ -> false

let word_at analysis offset =
  token_at analysis (found_once analysis) offset
  |> Option.and_then (fun ((at : Cst.Node.token), _) -> Token.name at.token)

let named (analysis : Driver.analysis) name =
  let once = found_once analysis in
  let stands_for (other : Cst.Node.token) =
    if Option.equal String.equal (Token.name other.token) (Some name) then
      subject analysis once other
      |> Option.map (fun subject -> { span = other.token.span; subject })
    else None
  in
  Cst.Node.tokens (Ast.syntax analysis.root.tree) |> List.filter_map stands_for
