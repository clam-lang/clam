type t = { green : Green.t; parent : t option; index : int }
type token = { token : Token.t; owner : t }
type element = Node of t | Token of token

let root green = { green; parent = None; index = 0 }
let kind n = n.green.kind

let equal a b =
  a.green == b.green
  &&
  match (a.parent, b.parent) with
  | Some p, Some q -> p.green == q.green && a.index = b.index
  | None, None -> true
  | Some _, None | None, Some _ -> false

let children n =
  let parent = Some n in
  n.green.children
  |> List.mapi (fun index -> function
    | Green.Tree green -> Node { green; parent; index }
    | Green.Token token -> Token { token; owner = n })

let child_nodes n =
  let parent = Some n in
  let rec go index = function
    | [] -> []
    | Green.Tree green :: rest ->
        { green; parent; index } :: go (index + 1) rest
    | Green.Token _ :: rest -> go (index + 1) rest
  in
  go 0 n.green.children

let find_child_node f n =
  let parent = Some n in
  let rec go index = function
    | [] -> None
    | Green.Tree green :: rest -> (
        match f { green; parent; index } with
        | Some _ as found -> found
        | None -> go (index + 1) rest)
    | Green.Token _ :: rest -> go (index + 1) rest
  in
  go 0 n.green.children

let tokens n =
  n.green.children
  |> List.filter_map (function
    | Green.Token token -> Some { token; owner = n }
    | Green.Tree _ -> None)

let parent n = n.parent

let rec ancestors n =
  n :: (match n.parent with Some p -> ancestors p | None -> [])

let token_ancestors t = ancestors t.owner

let rec edge_token pick (g : Green.t) =
  g.children |> pick
  |> List.find_map (function
    | Green.Token t -> Some t
    | Green.Tree t -> edge_token pick t)

let span n =
  match (edge_token Fun.id n.green, edge_token List.rev n.green) with
  | Some (a : Token.t), Some (b : Token.t) ->
      Some (Source.Span.make a.span.start b.span.stop)
  | Some _, None | None, (Some _ | None) -> None

let contains (sp : Source.Span.t) offset =
  sp.start <= offset && offset < sp.stop

let rec token_at_offset offset n =
  let kids = children n in
  let in_node =
    kids |> List.rev
    |> List.find_map (function
      | Node c
        when Option.fold ~none:false
               ~some:(fun sp -> contains sp offset)
               (span c) ->
          token_at_offset offset c
      | Node _ | Token _ -> None)
  in
  match in_node with
  | Some _ -> in_node
  | None ->
      kids
      |> List.find_map (function
        | Token t when contains t.token.span offset -> Some t
        | Token _ | Node _ -> None)

let rec covering (sp : Source.Span.t) n =
  let inside c =
    match span c with
    | Some s -> s.start <= sp.start && sp.stop <= s.stop
    | None -> false
  in
  match List.find_opt inside (child_nodes n) with
  | Some c -> covering sp c
  | None -> n
