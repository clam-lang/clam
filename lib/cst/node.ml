type t = { green : Green.t; parent : t option; index : int }
type token = { token : Token.t; owner : t }
type element = Node of t | Token of token

let root green = { green; parent = None; index = 0 }
let kind n = n.green.kind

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

let child_tokens n =
  n.green.children
  |> List.filter_map (function
    | Green.Token token -> Some { token; owner = n }
    | Green.Tree _ -> None)

let rec tokens n =
  children n
  |> List.concat_map (function Token t -> [ t ] | Node child -> tokens child)

let parent n = n.parent

let rec ancestors n =
  n :: (match n.parent with Some p -> ancestors p | None -> [])

let token_ancestors t = ancestors t.owner

let span n =
  Option.map
    (fun ({ first; last } : Green.edges) ->
      Source.Span.make first.span.start last.span.stop)
    n.green.edges

let rec span_within n =
  match (span n, n.parent) with
  | (Some _ as found), _ -> found
  | None, Some parent -> span_within parent
  | None, None -> None

let rec token_at_offset offset n =
  let kids = children n in
  let in_node =
    kids |> List.rev
    |> List.find_map (function
      | Node c
        when Option.fold ~none:false
               ~some:(fun sp -> Source.Span.contains sp offset)
               (span c) ->
          token_at_offset offset c
      | Node _ | Token _ -> None)
  in
  match in_node with
  | Some _ -> in_node
  | None ->
      kids
      |> List.find_map (function
        | Token t when Source.Span.contains t.token.span offset -> Some t
        | Token _ | Node _ -> None)
