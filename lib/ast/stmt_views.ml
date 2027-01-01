module Node = Cst.Node
open Ast_intf.Types
open Cast
open Children

module Block = struct
  let attributes = attributes
  let stmts n = child_views stmt n
end

module Return_stmt = struct
  let value n = first_child_view expr n
end

module Expr_stmt = struct
  let expr n = first_child_view expr n
end

let assign_op : Token.kind list -> assign_op option = function
  | [ Token.Eq ] -> Some Assign
  | [ StarEq ] -> Some (Op_assign Mul)
  | [ SlashEq ] -> Some (Op_assign Div)
  | [ PercentEq ] -> Some (Op_assign Rem)
  | [ PlusEq ] -> Some (Op_assign Add)
  | [ MinusEq ] -> Some (Op_assign Sub)
  | [ ShlEq ] -> Some (Op_assign Shl)
  | [ Gt; Gt; Eq ] -> Some (Op_assign Shr)
  | [ AmpEq ] -> Some (Op_assign Bit_and)
  | [ CaretEq ] -> Some (Op_assign Bit_xor)
  | [ BarEq ] -> Some (Op_assign Bit_or)
  | _ -> None

module Assign_stmt = struct
  let target = first_expr

  (* The tokens directly in the node are the operator and the `;`. *)
  let op n =
    syntax n |> Node.child_tokens
    |> List.map (fun (t : Node.token) -> t.token.kind)
    |> List.filter (fun k -> k <> Token.Semi)
    |> assign_op

  let value = second_expr
end

module Cond_header = struct
  let declaration n = first_child_view decl_written n
  let condition n = first_child_view expr n
end

module If_stmt = struct
  let header n = child Cst.CondHeader n
  let then_ n = elements n |> take_until Token.Else |> first stmt
  let else_ n = n |> after Token.Else |> first stmt
end

module Case_label = struct
  let attributes = attributes

  let label n =
    match (child Cst.CasePattern n, case n) with
    | Some pattern, _ -> Some (Label_pattern pattern)
    | None, Some (Case e) -> Some (Label_value e)
    | None, Some Default -> Some Label_default
    | None, None -> None
end

module Case_pattern = struct
  let ident_in =
    List.find_map (function
      | Node.Token t when is_ident t.token.kind -> Some t.token
      | Node.Token _ | Node.Node _ -> None)

  let name n = elements n |> take_until Token.LParen |> ident_in

  let binding n =
    let inside = after Token.LParen n in
    let is_pointer = List.exists (is_tok Token.Star) inside in
    ident_in inside
    |> Option.map (fun token ->
        if is_pointer then Pointer_to token else Copy token)
end

module Case_clause = struct
  let labels = children Cst.CaseLabel
  let body n = child_views stmt n
end

module Switch_stmt = struct
  let header n = child Cst.CondHeader n
  let clauses = children Cst.CaseClause
end

module While_stmt = struct
  let header n = child Cst.CondHeader n
  let body n = first_child_view stmt n
end

module Do_stmt = struct
  let body n = first_child_view stmt n
  let header n = child Cst.CondHeader n
end

module For_stmt = struct
  (* The first clause is always a node, and holds its own `;`. So the condition
     is what comes after that node and before the `;` that is directly in the
     header, and the step is what comes after that `;`:

       for (int i = 0; i < n; i++)

       '('   VarDecl      EBinary   ';'   ForList   ')'
             int i = 0;   i < n           i++

       for (;; i++)

       '('   EmptyStmt              ';'   ForList   ')'
             ;                            i++          *)
  let clauses n =
    match child Cst.ForHeader n |> Option.map (after Token.LParen) with
    | Some (Node.Node init :: rest) -> Some (init, rest)
    | Some (Node.Token _ :: _) | Some [] | None -> None

  let item c =
    match expr c with
    | Some e -> Some (Item_expr e)
    | None -> of_kind Cst.AssignStmt c |> Option.map (fun a -> Item_assign a)

  let list c =
    of_kind Cst.ForList c |> Option.map (fun list -> child_views item list)

  let init_of c =
    match (list c, decl c, of_kind Cst.EmptyStmt c) with
    | Some items, _, _ -> Some (For_items items)
    | None, Some d, _ -> Some (For_declaration d)
    | None, None, Some _ -> Some For_nothing
    | None, None, None -> None

  let init n = clauses n |> Option.and_then (fun (init, _) -> init_of init)

  let condition n =
    clauses n
    |> Option.and_then (fun (_, rest) ->
        rest |> take_until Token.Semi |> first expr)

  let step n =
    clauses n
    |> Option.and_then (fun (_, rest) ->
        rest |> drop_through Token.Semi |> first list)
    |> Option.value ~default:[]

  let body n = first_child_view stmt n
end

module Loop_stmt = struct
  let body n = child Cst.Block n
end

module Break_stmt = struct
  let label = ident
end

module Continue_stmt = struct
  let label = ident
end

module Defer_stmt = struct
  let body n = first_child_view stmt n
end

module Labeled_stmt = struct
  let label = ident
  let body n = first_child_view stmt n
end
