type piece =
  | Token of Token.t
  | Tree of Cst.t
  | Brackets of { opening : Token.t; inner : piece list; closing : Token.t }

type angles = Angle_brackets | Operators
type side = Opening | Closing | Neither

let side angles (kind : Token.kind) =
  match (kind, angles) with
  | (LParen | LBracket | LBrace), _ | Lt, Angle_brackets -> Opening
  | (RParen | RBracket | RBrace), _ | Gt, Angle_brackets -> Closing
  | _ -> Neither

let unbalanced () = invalid_arg "Bracketed.pieces: brackets are not balanced"

let pieces angles children =
  (* Up to the bracket that closes the one around, which is given back with what
     is after it. *)
  let rec go acc : Cst.child list -> _ = function
    | [] -> (List.rev acc, None)
    | Tree tree :: rest -> go (Tree tree :: acc) rest
    | Token token :: rest -> (
        match side angles token.kind with
        | Neither -> go (Token token :: acc) rest
        | Closing -> (List.rev acc, Some (token, rest))
        | Opening -> (
            match go [] rest with
            | inner, Some (closing, rest) ->
                go (Brackets { opening = token; inner; closing } :: acc) rest
            | _, None -> unbalanced ()))
  in
  match go [] children with
  | pieces, None -> pieces
  | _, Some _ -> unbalanced ()

let no_token () = invalid_arg "Bracketed: a tree without a token"

let rec first_token_of_tree (tree : Cst.t) =
  match tree.children with
  | [] -> no_token ()
  | Token token :: _ -> token
  | Tree tree :: _ -> first_token_of_tree tree

let rec last_token_of_tree (tree : Cst.t) =
  match List.rev tree.children with
  | [] -> no_token ()
  | Token token :: _ -> token
  | Tree tree :: _ -> last_token_of_tree tree

let first_token = function
  | Token token -> token
  | Tree tree -> first_token_of_tree tree
  | Brackets { opening; _ } -> opening

let last_token = function
  | Token token -> token
  | Tree tree -> last_token_of_tree tree
  | Brackets { closing; _ } -> closing
