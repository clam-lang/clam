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

  (* The name that a payload is bound to in [c(x)], or [c( *x)]. *)
  let bound argument =
    let name e =
      match e with
      | Expr_path p -> (
          match
            (Expr_views.Expr_path.path p, Expr_views.Expr_path.type_args p)
          with
          | Some path, None -> (
              match Type_views.Path.segments path with
              | [ token ] -> Some token
              | _ -> None)
          | _ -> None)
      | _ -> None
    in
    match argument with
    | Expr_prefix p when Expr_views.Expr_prefix.op p = Some Dereference ->
        Expr_views.Expr_prefix.operand p
        |> Option.and_then name
        |> Option.map (fun token -> Pointer_to token)
    | e -> name e |> Option.map (fun token -> Copy token)

  let case_name e =
    match e with
    | Some (Expr_path p) when Option.is_none (Expr_views.Expr_path.type_args p)
      -> (
        match Expr_views.Expr_path.path p with
        | Some path as name when List.length (Type_views.Path.segments path) = 1
          ->
            name
        | _ -> None)
    | _ -> None

  let binding_of arguments =
    match List.map bound arguments with
    | [ Some binding ] -> Binds binding
    | _ -> Other_arguments

  let pattern n =
    let named e binding =
      case_name e |> Option.map (fun name -> { name; binding })
    in
    match case n with
    | Some (Case (Expr_path _ as e)) -> named (Some e) Binds_nothing
    | Some (Case (Expr_call call)) ->
        named
          (Expr_views.Expr_call.callee call)
          (binding_of (Expr_views.Expr_call.args call))
    | Some (Case _ | Default) | None -> None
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

  let item c =
    match expr c with
    | Some e -> Some (Item_expr e)
    | None -> of_kind Cst.AssignStmt c |> Option.map (fun a -> Item_assign a)

  let list c =
    of_kind Cst.ForList c |> Option.map (fun list -> all_kids item list)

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
        rest |> take_until [ Token.Semi ] |> first expr)

  let step n =
    clauses n
    |> Option.and_then (fun (_, rest) ->
        rest |> drop_through [ Token.Semi ] |> first list)
    |> Option.value ~default:[]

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
