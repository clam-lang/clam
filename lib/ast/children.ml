module Node = Cst.Node
open Ast_intf.Types
open Cast

(* The interface shows how a part is found by the tokens around it. *)

let is_tok kind = function
  | Node.Token t -> t.token.kind = kind
  | Node.Node _ -> false

let rec drop_through kind = function
  | [] -> []
  | c :: rest -> if is_tok kind c then rest else drop_through kind rest

let trees cs =
  List.filter_map (function Node.Node t -> Some t | Node.Token _ -> None) cs

let first cast cs = cs |> trees |> List.find_map cast
let elements n = Node.children (syntax n)
let child_views cast n = syntax n |> Node.child_nodes |> List.filter_map cast
let first_child_view cast n = Node.find_child_node cast (syntax n)

let find_token f n =
  syntax n |> Node.child_tokens
  |> List.find_map (fun (t : Node.token) -> f t.token)

let token_as f n = find_token (fun (t : Token.t) -> f t.kind) n

let child_tokens pred n =
  syntax n |> Node.child_tokens
  |> List.filter_map (fun (t : Node.token) ->
      if pred t.token.kind then Some t.token else None)

let child_token pred n =
  find_token (fun (t : Token.t) -> if pred t.kind then Some t else None) n

let rec take_until kind = function
  | [] -> []
  | c :: rest -> if is_tok kind c then [] else c :: take_until kind rest

let after kind n = drop_through kind (elements n)
let is_ident = function Token.Ident _ -> true | _ -> false
let ident n = child_token is_ident n
let child kind n = first_child_view (of_kind kind) n
let children kind n = child_views (of_kind kind) n
let within kind list n = child kind n |> Option.fold ~none:[] ~some:list
let attributes n = children Cst.AttrSpec n

let first_expr n =
  match child_views expr n with first :: _ -> Some first | [] -> None

let second_expr n =
  match child_views expr n with _ :: second :: _ -> Some second | _ -> None

let third_expr n =
  match child_views expr n with _ :: _ :: third :: _ -> Some third | _ -> None

let keyword_class k =
  match Token.classify k with
  | Keyword_token keyword -> Some keyword
  | Name_token | Constant_token | Macro_token | Punctuator_token | End_token ->
      None

let is_qualifier k = keyword_class k = Some Token.Type_qualifier
let is_storage_specifier k = keyword_class k = Some Token.Storage_specifier

let type_arg c =
  match type_ c with
  | Some t -> Some (Arg_type t)
  | None ->
      of_kind Cst.AutoArg c
      |> Option.and_then (child_token (fun _ -> true))
      |> Option.map (fun t -> Arg_auto t)

let type_args n = child_views type_arg n
let type_params n = within Cst.TypeParams (children Cst.TypeParam) n

let variadic n =
  child Cst.Variadic n |> Option.and_then (child_token (fun _ -> true))

let case n =
  match
    (child_token (fun k -> k = Token.Default) n, first_child_view expr n)
  with
  | Some _, _ -> Some Default
  | None, Some e -> Some (Case e)
  | None, None -> None
