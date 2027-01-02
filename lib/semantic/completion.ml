open Ast

type kind = Entity of Modules.entity_kind | Module | Functor | Module_type
type item = { name : string; text : string; kind : kind }
type t = { replaces : Source.Span.t; items : item list }

(* {1 The word at the cursor} *)

(* A keyword is a word too: `if` can be the start of a name. *)
let is_word ({ kind; _ } : Token.t) =
  match kind with Ident _ -> true | kind -> Token.is_keyword kind

(* What the cursor is at: the word that it is in or at the end of, or an empty
   span, and whether the token before that is a `::`. A word that starts at the
   cursor is not replaced, as the `p` of `f(shape:: |p)`, which is a name of its
   own. *)
type cursor = { word : Source.Span.t; after_colons : bool }

let cursor_at tokens offset =
  let word =
    List.find_map
      (fun ({ token; _ } : Cst.Node.token) ->
        let { Source.Span.start; stop } = token.span in
        if
          is_word token
          && Source.Offset.compare start offset < 0
          && Source.Offset.compare offset stop <= 0
        then Some token.span
        else None)
      tokens
    |> Option.value ~default:(Source.Span.make offset offset)
  in
  let before =
    List.fold_left
      (fun before ({ token; _ } : Cst.Node.token) ->
        if Source.Offset.compare token.span.stop word.start <= 0 then Some token
        else before)
      None tokens
  in
  let after_colons =
    match before with
    | Some { kind = ColonColon; _ } -> true
    | Some _ | None -> false
  in
  { word; after_colons }

(* An identifier that no token of the file is. *)
let unused_name tokens =
  let names =
    List.filter_map
      (fun ({ token; _ } : Cst.Node.token) -> Token.name token)
      tokens
    |> String.Set.of_list
  in
  let rec first_unused number =
    let name = Format.sprintf "completion_%d" number in
    if String.Set.mem name names then first_unused (number + 1) else name
  in
  first_unused 0

(* {1 The path that the unused name is in} *)

(* What the last name of a path can be, by what is around the path:

     shape::sum(p)    shape::Point p             Entity_name
     module m = coll::cell(ints);                Module_or_functor_name
     module m : ord::Ord = ints;                 Module_type_name
     using shape::Point;                         Used_name, which is anything
     using module coll::ints;  cell(coll::ints)  Only_module_name

   The tag of `struct c::point` is an Only_module_name too: tags are not
   offered, and the modules before one are. *)
type ending =
  | Entity_name
  | Module_or_functor_name
  | Module_type_name
  | Used_name
  | Only_module_name

let ending_in_module_expr (name : Token.t) = function
  | Me_path _ -> Some Module_or_functor_name
  | Me_apply apply ->
      let is_functor =
        Me_apply.functor_ apply |> Option.and_then span
        |> Option.exists (fun functor_ ->
            Source.Span.contains functor_ name.span.start)
      in
      Some (if is_functor then Module_or_functor_name else Only_module_name)
  | Me_macro _ | Me_switch _ | Me_error _ -> None

let ending_in_using decl =
  Using_decl.form decl
  |> Option.map (function
    | Using_module _ | Using_names _ -> Only_module_name
    | Using_name _ -> Used_name)

(* What [node], which has the path of [name] in it, says that the path ends in.
   It is [None] where a node around it says so. *)
let ending_in name node =
  match
    (specifier node, expr node, module_type node, module_expr node, decl node)
  with
  | Some (Spec_tag _), _, _, _, _ -> Some Only_module_name
  | Some (Spec_name _), _, _, _, _ -> Some Entity_name
  | _, Some (Expr_error _), _, _, _ -> None
  | _, Some _, _, _, _ -> Some Entity_name
  | _, _, Some (Mt_path _ | Mt_with _), _, _ -> Some Module_type_name
  | _, _, _, Some module_expr, _ -> ending_in_module_expr name module_expr
  | _, _, _, _, Some (Decl_using decl) -> ending_in_using decl
  | _ -> None

(* The name before [name] in [segments], and whether [name] is the last. *)
let rec before_in segments (name : Token.t) =
  match segments with
  | before :: ({ span; _ } : Token.t) :: rest
    when Source.Span.equal span name.span ->
      Some (before, List.is_empty rest)
  | _ :: rest -> before_in rest name
  | [] -> None

(* A path up to the unused name: the module that the names before it stand for,
   what the path can end in there, and the unused name itself. *)
type unfinished_path = {
  module_ : Modules.t;
  ending : ending;
  at : Cst.Node.token;
}

let module_named (analysis : Driver.analysis) (token : Token.t) =
  Named.at (Lazy.force analysis.root.named) token.span.start
  |> List.find_map (fun ({ referent; _ } : Named.name) ->
      match referent with
      | Module { module_; name = _ } -> Some module_
      | Symbol _ | Functor _ | Module_type _ | Member _ -> None)

let unfinished_path (analysis : Driver.analysis) (at : Cst.Node.token) =
  let ending () =
    List.find_map (ending_in at.token) (Cst.Node.token_ancestors at)
  in
  path at.owner
  |> Option.and_then (fun path -> before_in (Path.segments path) at.token)
  |> Option.and_then (fun (before, is_last) ->
      match
        ( module_named analysis before,
          if is_last then ending () else Some Only_module_name )
      with
      | Some module_, Some ending -> Some { module_; ending; at }
      | Some _, None | None, _ -> None)

(* {1 What is offered} *)

let item kind name = { name; text = Token.spell_name name; kind }
let entity (name, ({ kind; _ } : Modules.entity)) = item (Entity kind) name
let entities module_ = List.map entity (Modules.known_entities module_)

let is_functor node =
  match decl node with
  | Some (Decl_module decl) -> Option.is_some (Module_decl.params decl)
  | Some
      ( Decl_type _ | Decl_var _ | Decl_fn _ | Decl_static_assert _
      | Decl_macro _ | Decl_attr _ | Decl_module_type _ | Decl_using _
      | Decl_error _ )
  | None ->
      false

(* The entities of [module_] that an expression or a type at [at] can name. It
   is an error there to use something `static` of a C header that is in another
   C file than the code, as in the body of a functor. *)
let usable_entities (analysis : Driver.analysis) (at : Cst.Node.token) module_ =
  let user : Interface.Static_of_header.user =
    if List.exists is_functor (Cst.Node.token_ancestors at) then Functors
    else File (Modules.id analysis.root.names)
  in
  let ({ value; real_value; _ } : Interface.declarations) =
    Interface.declarations ~real:None analysis.types
  in
  let is_other_copy symbol name =
    real_value symbol
    |> Option.exists (fun real ->
        value real ~used_at:at.token.span
        |> Option.and_then Interface.static
        |> Option.and_then
             (Interface.Static_of_header.other_copy user ~path:[] ~name real)
        |> Option.is_some)
  in
  Modules.known_entities module_
  |> List.filter (fun (name, ({ symbol; _ } : Modules.entity)) ->
      not (is_other_copy symbol name))
  |> List.map entity

let modules_and_functors ~loaded module_ =
  Modules.module_names module_
  |> List.filter_map (fun name ->
      match Modules.find_module ~loaded name module_ with
      | Some (Known found) -> Some (name, found)
      | Some (Unknown | Unusable _) | None -> None)
  |> List.partition_map (fun (name, (found : Modules.module_)) ->
      match found with
      | Plain _ -> Left (item Module name)
      | Functor _ -> Right (item Functor name))

let module_types module_ =
  Modules.known_module_types module_
  |> List.map (fun (name, _) -> item Module_type name)

(* A module is offered for each ending, as the path can go on from it. *)
let items (analysis : Driver.analysis) { module_; ending; at } =
  let modules, functors =
    modules_and_functors ~loaded:analysis.loaded module_
  in
  match ending with
  | Entity_name -> usable_entities analysis at module_ @ modules
  | Module_or_functor_name -> modules @ functors
  | Module_type_name -> modules @ module_types module_
  | Used_name -> entities module_ @ modules @ functors @ module_types module_
  | Only_module_name -> modules

(* Checks the file with [name], which nothing in it has, in the place of
   [replaces], and gives what can stand there. The space after [name] keeps it
   apart from a word that starts at the cursor. *)
let items_at workspace path ~text ~name replaces =
  let text =
    Replaced.make ~text ~spans:[ replaces ] ~by:(name ^ " ") |> Replaced.text
  in
  match Workspace.check_edited workspace [ { path; text } ] [ path ] with
  | [ Ok edited ] ->
      Cst.Node.token_at_offset replaces.start (syntax edited.root.tree)
      |> Option.and_then (unfinished_path edited)
      |> Option.fold ~none:[] ~some:(items edited)
  | [ Error (_ : Driver.failure) ] -> []
  | [] | _ :: _ :: _ -> failwith "the check of one file gave another number"

let at workspace path offset =
  match Workspace.analysis workspace path with
  | Error (_ : Driver.failure) -> None
  | Ok { root = { text; tree; _ }; _ } -> (
      let tokens = Cst.Node.tokens (syntax tree) in
      let { word; after_colons } = cursor_at tokens offset in
      if not after_colons then None
      else
        match items_at workspace path ~text ~name:(unused_name tokens) word with
        | [] -> None
        | _ :: _ as items -> Some { replaces = word; items })
