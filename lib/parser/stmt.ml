open Machinery
open Grammar_intf
module C = Cst

(* Blocks, and only the statements a first function needs: `return`,
   expression statements, declarations and nested blocks. *)
module Make (E : EXPR) (D : DECL) = struct
  let statement_keyword : Token.kind -> bool = function
    | Token.If | Else | Switch | Case | Default | While | Do | For | Break
    | Continue | Goto | Defer | Fallthrough ->
        true
    | _ -> false

  (* The one place that says a statement is not parsed yet. The next step
     replaces it. *)
  let unsupported_statement st m =
    not_implemented_yet st;
    skip_item st;
    finish st m C.ErrorTree

  let return_ st m =
    advance st;
    if not (at st Token.Semi) then E.expr st;
    expect_semi st;
    finish st m C.ReturnStmt

  let expr_stmt st m =
    E.expr st;
    expect_semi st;
    finish st m C.ExprStmt

  let name_item st m =
    match D.try_declaration st m with
    | Declaration -> ()
    | Not_declaration -> expr_stmt st m

  let rec block_at st m =
    let opening = current st in
    advance st;
    while not (at st Token.RBrace || at_eof st) do
      block_item st
    done;
    expect_closing st Token.RBrace opening;
    finish st m C.Block

  and block_item st =
    let m = open_ st in
    let attributes = Attrs.attributes st in
    match (nth st 0, attributes) with
    | Token.Semi, Bare ->
        advance st;
        finish st m C.EmptyStmt
    | Token.Semi, Attributed ->
        D.declaration_after_attributes st m ~attributes ~level:Block_level
    | Token.Ident _, (Attributed | Bare) -> name_item st m
    | Token.LBrace, (Attributed | Bare) -> block_at st m
    | Token.Return, (Attributed | Bare) -> return_ st m
    | k, (Attributed | Bare) when D.declaration_only_first k ->
        D.declaration_after_attributes st m ~attributes ~level:Block_level
    | Token.Macro_name _, (Attributed | Bare) when Directive.at_removed st ->
        Directive.line st m
    | k, (Attributed | Bare) when statement_keyword k ->
        unsupported_statement st m
    | k, (Attributed | Bare) when expr_first k -> expr_stmt st m
    | _, (Attributed | Bare) -> junk_at st m "a statement"

  let block st = block_at st (open_ st)
end
