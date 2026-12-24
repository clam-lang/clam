open Machinery
open Grammar_intf
module C = Cst

module Make (E : EXPR) (D : DECL) = struct
  type item = Declaration_item | Statement_item

  (* Whether the parentheses of a statement can hold a declaration. *)
  type declares = May_declare | Must_not_declare

  let statement_only_first : Token.kind -> bool = function
    | Token.Return | If | Switch | While | Do | For | Break | Continue | Goto
    | Defer | Fallthrough ->
        true
    | _ -> false

  let loop_or_switch : Token.kind -> bool = function
    | Token.While | Do | For | Switch -> true
    | _ -> false

  (* Diagnostics *)

  let declaration_as_body st span =
    error_at st span ~label:"a declaration with no block around it"
      ~notes:[ "write it in a block: `{ ... }`" ]
      "the body of a statement must not be a declaration"

  let declaration_in_while st span =
    error_at st span ~label:"a declaration"
      ~notes:
        [
          "`if`, `switch` and `for` can declare a variable in their parentheses";
        ]
      "the condition of `while` must be an expression"

  let label_outside_switch st =
    error st ~label:"not directly in a `switch`"
      (Printf.sprintf "%s must be directly inside the braces of a `switch`"
         (describe (nth st 0)))

  let statement_before_label st =
    error st ~label:"before the first label"
      "a statement in a `switch` must come after a `case` or `default` label"

  let label_not_on_loop st span =
    error_at st span ~label:"a label on another statement"
      ~notes:
        [
          "a label is what `break label;` and `continue label;` name; there is \
           no `goto`";
        ]
      "a label must name a loop or a `switch`"

  let goto_removed st =
    error st ~label:"not part of the language"
      ~notes:
        [
          "label a loop or a `switch`, as in `outer: while (...)`, then leave \
           it with `break outer;` or start its next iteration with `continue \
           outer;`";
          "code that must run when a block is left is written `defer statement`";
        ]
      "there is no `goto`: write a labeled `break` or `continue`, or `defer`"

  let fallthrough_attribute st attribute =
    error_at st (span_of st attribute) ~label:"an attribute"
      "falling into the next case must be written as the statement \
       `fallthrough;`"

  let else_without_if st =
    error st ~label:"no `if` before it" "`else` must follow the body of an `if`"

  (* Statements with no statement inside them *)

  let empty st m =
    advance st;
    finish st m C.EmptyStmt

  let return_ st m =
    advance st;
    if not (at st Token.Semi) then E.expression st;
    expect_semi st;
    finish st m C.ReturnStmt

  let expr_stmt st m =
    E.expression st;
    expect_semi st;
    finish st m C.ExprStmt

  (* `break;`, `break label;`, and the same for `continue` *)
  let jump st m kind =
    advance st;
    if is_ident (nth st 0) then advance st
    else if is_keyword (nth st 0) && nth st 1 = Token.Semi then
      skip_expected_name st "a label";
    expect_semi st;
    finish st m kind

  let fallthrough st m =
    advance st;
    expect_semi st;
    finish st m C.FallthroughStmt

  let goto st m =
    goto_removed st;
    advance st;
    if is_ident (nth st 0) then advance st;
    expect_semi st;
    finish st m C.ErrorTree

  (* `while: for (;;)`: a keyword where a label's name should be. *)
  let keyword_label st k =
    is_keyword k && (not (case_label_first k)) && nth st 1 = Token.Colon

  let at_fallthrough_attribute st =
    Attrs.at_attributes st
    && nth st 2 = Token.Fallthrough
    && nth st 3 = Token.RBracket
    && nth st 4 = Token.RBracket

  (* `[[fallthrough]];`, C23's spelling *)
  let c_fallthrough st =
    let m = open_ st in
    let first = position st in
    advance_n st 5;
    fallthrough_attribute st { first; last = position st };
    ignore (eat st Token.Semi);
    finish st m C.ErrorTree

  (* Attributes can come before a label or before a statement, so they are
     looked past and then read again. *)
  let attributes_then_label st =
    let start = checkpoint st in
    let found =
      attempt st (fun () ->
          ignore (Attrs.attributes st);
          if case_label_first (nth st 0) then Some () else None)
    in
    rollback st start;
    Option.is_some found

  let at_case_label st =
    case_label_first (nth st 0)
    || (Attrs.at_attributes st && attributes_then_label st)

  (* `case e:` or `default:`, after its attributes *)
  let label_after_attributes st =
    if eat st Token.Case then E.expression st else advance st

  let case_label st =
    let m = open_ st in
    ignore (Attrs.attributes st);
    label_after_attributes st;
    expect st Token.Colon;
    finish st m C.CaseLabel

  let for_init_expr st m =
    E.expression st;
    expect st Token.Semi;
    finish st m C.ExprStmt

  let for_init st =
    let m = open_ st in
    match nth st 0 with
    | Token.Semi -> empty st m
    | Token.Ident _ -> (
        match D.try_declaration st m with
        | Declaration -> ()
        | Not_declaration -> for_init_expr st m)
    | k when D.declaration_only_first k ->
        D.declaration_after_attributes st m ~attributes:Bare ~level:Block_level
    | _ -> for_init_expr st m

  (* A clause can be empty, and none starts with the `{` of the body. *)
  let clause_end st =
    at st Token.Semi || at st Token.RParen || at st Token.LBrace

  let for_clauses st =
    for_init st;
    if not (clause_end st) then E.expression st;
    expect st Token.Semi;
    if not (clause_end st) then E.expression st

  (* `(init; condition; step)` *)
  let for_header st =
    let m = open_ st in
    if at st Token.LParen then (
      let opening = current st in
      advance st;
      for_clauses st;
      expect_closing st Token.RParen opening)
    else (
      expected st "`(`";
      if not (at st Token.LBrace || stmt_end (nth st 0)) then for_clauses st;
      ignore (eat st Token.RParen));
    finish st m C.ForHeader

  let declared_in_condition st ~declares declaration =
    match declares with
    | May_declare -> ()
    | Must_not_declare -> declaration_in_while st (span_of st declaration)

  (* What is in the parentheses of `if`, `switch` and `while`: C2y's
     selection-header. *)
  let condition st ~declares =
    let first = position st in
    let declared () =
      declared_in_condition st ~declares { first; last = position st }
    in
    match D.header_declaration st with
    | Header_no_declaration -> E.expression st
    | Header_declaration_alone -> declared ()
    | Header_declaration_then_condition ->
        declared ();
        E.expression st

  let cond_header st ~declares =
    let m = open_ st in
    if at st Token.LParen then (
      let opening = current st in
      advance st;
      condition st ~declares;
      expect_closing st Token.RParen opening)
    else (
      expected st "`(`";
      if expr_first (nth st 0) && not (at st Token.LBrace) then E.expression st;
      ignore (eat st Token.RParen));
    finish st m C.CondHeader

  let rec block_at st m =
    let opening = current st in
    advance st;
    block_items st;
    expect_closing st Token.RBrace opening;
    finish st m C.Block

  and block_items st =
    while not (at st Token.RBrace || at_eof st) do
      ignore (block_item st)
    done

  and lost_statements st ~margin =
    let indented () = (not (at_line_start st)) || (current st).col > margin in
    ignore (block_item st);
    while (not (at st Token.RBrace || at_eof st)) && indented () do
      ignore (block_item st)
    done;
    if at st Token.RBrace && at_line_start st && (current st).col >= margin then
      advance st

  and unbraced_block st =
    let m = open_ st in
    block_items st;
    ignore (eat st Token.RBrace);
    finish st m C.Block

  and block_item st =
    nested st
      ~too_deep:(fun () ->
        stray st;
        Statement_item)
      (fun () -> item_with_attributes st)

  and item_with_attributes st =
    if at_fallthrough_attribute st then (
      c_fallthrough st;
      Statement_item)
    else
      let m = open_ st in
      let attributes = Attrs.attributes st in
      item st m ~attributes

  and item st m ~attributes =
    match (nth st 0, attributes) with
    | Token.Semi, Bare ->
        empty st m;
        Statement_item
    | Token.Ident _, (Attributed | Bare) -> name_item st m
    | k, (Attributed | Bare) when keyword_label st k ->
        expected_name st "a label";
        labeled st m;
        Statement_item
    | Token.Semi, Attributed -> declaration st m ~attributes
    | k, (Attributed | Bare) when D.declaration_only_first k ->
        declaration st m ~attributes
    | _, (Attributed | Bare) ->
        keyword_item st m;
        Statement_item

  and declaration st m ~attributes =
    D.declaration_after_attributes st m ~attributes ~level:Block_level;
    Declaration_item

  (* A name starts a label, a declaration or an expression. *)
  and name_item st m =
    if nth st 1 = Token.Colon then (
      labeled st m;
      Statement_item)
    else declaration_or_expression st m

  and declaration_or_expression st m =
    match D.try_declaration st m with
    | Declaration -> Declaration_item
    | Not_declaration ->
        expr_stmt st m;
        Statement_item

  and keyword_item st m =
    match nth st 0 with
    | Token.LBrace -> block_at st m
    | Return -> return_ st m
    | If -> if_ st m
    | Switch -> switch st m
    | While -> while_ st m
    | Do -> do_ st m
    | For -> for_ st m
    | Break -> jump st m C.BreakStmt
    | Continue -> jump st m C.ContinueStmt
    | Defer -> defer st m
    | Fallthrough -> fallthrough st m
    | Goto -> goto st m
    | Case | Default -> misplaced_label st m
    | Else -> stray_else st m
    | Macro_name _ when Directive.at_removed st -> Directive.line st m
    | k when expr_first k -> expr_stmt st m
    | _ -> junk_at st m "a statement"

  (* The body of `if`, a loop, `defer` or a label: as in C23, a statement and
     not a declaration. *)
  and statement st =
    if at st Token.RBrace || at_eof st then expected st "a statement"
    else
      let first = current st in
      match block_item st with
      | Declaration_item -> declaration_as_body st first.span
      | Statement_item -> ()

  and if_ st m =
    advance st;
    cond_header st ~declares:May_declare;
    statement st;
    if eat st Token.Else then statement st;
    finish st m C.IfStmt

  and stray_else st m =
    else_without_if st;
    advance st;
    statement st;
    finish st m C.ErrorTree

  and while_ st m =
    advance st;
    cond_header st ~declares:Must_not_declare;
    statement st;
    finish st m C.WhileStmt

  and do_ st m =
    advance st;
    statement st;
    if eat st Token.While then cond_header st ~declares:Must_not_declare
    else expected st "`while`";
    expect_semi st;
    finish st m C.DoStmt

  and for_ st m =
    advance st;
    for_header st;
    statement st;
    finish st m C.ForStmt

  and defer st m =
    advance st;
    statement st;
    finish st m C.DeferStmt

  (* `name: while ...`. A label on anything else is reported, and what it is
     on is read as a block item. *)
  and labeled st m =
    let label = current st in
    advance_n st 2;
    if loop_or_switch (nth st 0) then statement st
    else (
      label_not_on_loop st label.span;
      if not (at st Token.RBrace || at_eof st) then ignore (block_item st));
    finish st m C.LabeledStmt

  and switch st m =
    advance st;
    cond_header st ~declares:May_declare;
    if at st Token.LBrace then switch_body st
    else (
      expected st "`{`";
      if at_case_label st then unbraced_switch_body st);
    finish st m C.SwitchStmt

  (* `case` and `default` appear only here, directly inside the braces. *)
  and switch_body st =
    let opening = current st in
    advance st;
    case_clauses st;
    expect_closing st Token.RBrace opening

  (* The clauses of a switch whose `{` is missing. *)
  and unbraced_switch_body st =
    case_clauses st;
    ignore (eat st Token.RBrace)

  and case_clauses st =
    while not (at st Token.RBrace || at_eof st) do
      if at_case_label st then case_clause st else unlabeled_items st
    done

  (* A label that is not directly in a `switch`, read with the clauses after
     it, so that a `switch` that lost its head is reported once. *)
  and misplaced_label st m =
    label_outside_switch st;
    label_after_attributes st;
    ignore (eat st Token.Colon);
    case_body st;
    case_clauses st;
    finish st m C.ErrorTree

  (* One or more labels, then the block items they share. *)
  and case_clause st =
    let m = open_ st in
    while at_case_label st do
      case_label st
    done;
    case_body st;
    finish st m C.CaseClause

  and case_body st =
    while not (at st Token.RBrace || at_eof st || at_case_label st) do
      ignore (block_item st)
    done

  and unlabeled_items st =
    let m = open_ st in
    statement_before_label st;
    case_body st;
    finish st m C.ErrorTree

  let block st = block_at st (open_ st)
end
