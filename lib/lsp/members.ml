open Ast

type bodies = Ty.Body_id.t Source.Offset.Map.t
type declared = { body_id : Ty.Body_id.t; index : int; name : string }

(* Those that are written in the root: not one of an instance or an application,
   which has the place of the body it is made from. *)
let bodies_of ({ root; structs; _ } : Driver.analysis) =
  let module_id = Modules.id root.names in
  let is_in_root id =
    Symbol.Module_id.equal (Ty.Body_id.module_id id) module_id
    && Option.is_none (Ty.Body_id.instance id)
    && Option.is_none (Ty.Body_id.application id)
    &&
    match Ty.Body_id.place id with
    | Top_level origin -> origin = root.origin
    | In_function -> root.origin = Implementation
  in
  Ty.Body_id.Map.fold
    (fun id _ bodies ->
      if is_in_root id then
        Source.Offset.Map.add (Ty.Body_id.start id) id bodies
      else bodies)
    structs Source.Offset.Map.empty

let items_of node =
  match Ast.specifier node with
  | Some (Spec_struct body) -> Some (Ty_struct.members body)
  | Some (Spec_enum_union body) -> Some (Ty_enum_union.members body)
  | Some
      ( Spec_basic _ | Spec_name _ | Spec_tag _ | Spec_enum _ | Spec_typeof _
      | Spec_error _ )
  | None ->
      None

(* The names that the items declare themselves, and not those in a struct in
   one of them. *)
let names items =
  items
  |> List.concat_map (function
    | Member_declaration member -> Member.declarators member
    | Member_static_assert _ | Member_error _ -> [])
  |> List.filter_map Member_declarator.name

let declared_by (analysis : Driver.analysis) bodies (name : Cst.Node.token) =
  let declares node =
    items_of node
    |> Option.and_then (fun items ->
        if
          List.exists
            (fun (token : Token.t) ->
              Source.Span.equal token.span name.token.span)
            (names items)
        then Cst.Node.span node
        else None)
  in
  match
    ( Token.name name.token,
      List.find_map declares (Cst.Node.token_ancestors name) )
  with
  | Some written, Some { start; _ } ->
      Source.Offset.Map.find_opt start bodies
      |> Option.and_then (fun body_id ->
          Ty.all_members analysis.structs body_id
          |> List.find_mapi (fun index ({ name; _ } : Ty.member) ->
              if Option.equal String.equal name (Some written) then
                Some { body_id; index; name = written }
              else None))
  | Some _, None | None, _ -> None

let name_in_body (first : Cst.Node.token) name =
  List.find_map items_of (Cst.Node.token_ancestors first)
  |> Option.and_then (fun items ->
      names items
      |> List.find_opt (fun token ->
          Option.equal String.equal (Token.name token) (Some name)))
