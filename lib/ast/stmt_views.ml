module Node = Cst.Node
open Ast_intf.Types
open Cast
open Children

module Block = struct
  let attributes = attributes
  let stmts n = all_kids stmt n
end

module Return_stmt = struct
  let value n = first_kid expr n
end

module Expr_stmt = struct
  let expr n = first_kid expr n
end

let assign_op : Token.kind list -> assign_op option = function
  | [ Token.Eq ] -> Some Assign
  | [ StarEq ] -> Some (Compound Mul)
  | [ SlashEq ] -> Some (Compound Div)
  | [ PercentEq ] -> Some (Compound Rem)
  | [ PlusEq ] -> Some (Compound Add)
  | [ MinusEq ] -> Some (Compound Sub)
  | [ ShlEq ] -> Some (Compound Shl)
  | [ Gt; Gt; Eq ] -> Some (Compound Shr)
  | [ AmpEq ] -> Some (Compound Bit_and)
  | [ CaretEq ] -> Some (Compound Bit_xor)
  | [ BarEq ] -> Some (Compound Bit_or)
  | _ -> None

module Assign_stmt = struct
  let target = nth_expr 0

  (* The tokens directly in the node are the operator and the `;`. *)
  let op n =
    syntax n |> Node.tokens
    |> List.map (fun (t : Node.token) -> t.token.kind)
    |> List.filter (fun k -> k <> Token.Semi)
    |> assign_op

  let value = nth_expr 1
end

module Cond_header = struct
  let declaration n = first_kid decl_written n
  let condition n = first_kid expr n
end

module If_stmt = struct
  let header n = child Cst.CondHeader n
  let then_ n = kids n |> take_until [ Token.Else ] |> first stmt
  let else_ n = n |> after [ Token.Else ] |> first stmt
end

module Case_label = struct
  let attributes = attributes
  let case = case
end

module Case_clause = struct
  let labels = children Cst.CaseLabel
  let body n = all_kids stmt n
end

module Switch_stmt = struct
  let header n = child Cst.CondHeader n
  let clauses = children Cst.CaseClause
end

module While_stmt = struct
  let header n = child Cst.CondHeader n
  let body n = first_kid stmt n
end

module Do_stmt = struct
  let body n = first_kid stmt n
  let header n = child Cst.CondHeader n
end

module For_stmt = struct
  (* The first clause is always a node, so the condition is what comes after
     it and before the header's own `;`. *)
  let clauses n =
    match child Cst.ForHeader n |> Option.map (after [ Token.LParen ]) with
    | Some (Node.Node init :: rest) -> Some (init, rest)
    | Some (Node.Token _ :: _) | Some [] | None -> None

  let init_of c =
    match category c with
    | Decl d -> Some (For_declaration d)
    | Stmt (Stmt_expr e) -> Option.map (fun e -> For_expr e) (Expr_stmt.expr e)
    | Stmt (Stmt_assign a) -> Some (For_assign a)
    | Stmt (Stmt_empty _) -> Some For_nothing
    | Stmt
        ( Stmt_decl _ | Stmt_block _ | Stmt_return _ | Stmt_if _ | Stmt_switch _
        | Stmt_while _ | Stmt_do _ | Stmt_for _ | Stmt_break _ | Stmt_continue _
        | Stmt_defer _ | Stmt_fallthrough _ | Stmt_labeled _ | Stmt_error _ )
    | Error_tree _ | Whole_type _ | Specifier _ | Suffix _ | Expr _ | Either _
    | Module_type _ | Module_expr _ | Part ->
        None

  let init n = clauses n |> Option.and_then (fun (init, _) -> init_of init)

  let condition n =
    clauses n
    |> Option.and_then (fun (_, rest) ->
        rest |> take_until [ Token.Semi ] |> first expr)

  let step_of c =
    match expr c with
    | Some e -> Some (Step_expr e)
    | None -> of_kind Cst.AssignStmt c |> Option.map (fun a -> Step_assign a)

  let step n =
    clauses n
    |> Option.and_then (fun (_, rest) ->
        rest |> drop_through [ Token.Semi ] |> first step_of)

  let body n = first_kid stmt n
end

module Break_stmt = struct
  let label = ident
end

module Continue_stmt = struct
  let label = ident
end

module Defer_stmt = struct
  let body n = first_kid stmt n
end

module Labeled_stmt = struct
  let label = ident
  let body n = first_kid stmt n
end
