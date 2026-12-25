open Machinery
open Grammar_intf
module C = Cst

module Make (E : EXPR) (D : DECL) = struct
  type item = Declaration_item | Statement_item
  type declares = May_declare | Must_not_declare

  let statement_only_first : Token.kind -> bool = function
    | Token.Return | If | Switch | While | Do | For | Break | Continue | Goto
    | Defer ->
        true
    | _ -> false

  let loop_or_switch : Token.kind -> bool = function
    | Token.While | Do | For | Switch -> true
    | _ -> false

  let declaration_as_body st span =
    error_at st span ~label:"declaration with no block around it"
      ~notes:[ Help "write it in a block: `{ ... }`" ]
      "expected a statement, found a declaration"

  let declaration_in_do_while st span =
    error_at st span ~label:"not an expression"
      ~notes:
        [
          Note
            "the condition of `do`-`while` comes after the body, where the \
             variable would not be in scope";
          Help "use `while (...) { }` to declare a variable in the condition";
        ]
      "expected an expression, found a declaration"

  let label_outside_switch st =
    error st ~label:"not directly in the braces of a `switch`"
      (Format.asprintf "%a outside of a `switch`" pp_described (nth st 0))

  let statement_before_label st =
    error st ~label:"expected `case` or `default`"
      "statement before the first label of a `switch`"

  let label_not_on_loop st span =
    error_at st span ~label:"unexpected label"
      ~notes:
        [
          Note
            "a label is what `break label;` and `continue label;` name; there \
             is no `goto`";
        ]
      "label on a statement that is not a loop or a `switch`"

  let label_after_defer st span =
    error_at st span ~label:"unexpected label"
      ~notes:
        [
          Help
            "put the labeled statement in a block: `defer { outer: while (...) \
             { ... } }`";
        ]
      "label on a deferred statement"

  let label_on_label st span =
    error_at st span ~label:"another label follows this one"
      "multiple labels on one statement"

  let goto_removed st =
    error st ~label:"not part of the language"
      ~notes:
        [
          Help
            "label a loop or a `switch`, as in `outer: while (...)`, then \
             leave it with `break outer;` or start its next iteration with \
             `continue outer;`";
          Help "use `defer` to run code when a block is left";
        ]
      "`goto` is not supported"

  let else_without_if st =
    error st ~label:"no `if` before this" "`else` without an `if`"

  let empty st m =
    advance st;
    finish st m C.EmptyStmt

  let return_ st m =
    advance st;
    if not (at st Token.Semi) then E.expression st;
    expect_semi st;
    finish st m C.ReturnStmt

  let statement_kind = function
    | Assignment_read -> C.AssignStmt
    | Expression_read -> C.ExprStmt

  let expr_stmt st m =
    let kind = statement_kind (E.expression_or_assignment st) in
    expect_semi st;
    finish st m kind

  let jump st m kind =
    advance st;
    if is_ident (nth st 0) then advance st
    else if is_keyword (nth st 0) && nth st 1 = Token.Semi then
      skip_expected_name st "a label";
    expect_semi st;
    finish st m kind

  let goto st m =
    goto_removed st;
    advance st;
    if is_ident (nth st 0) then advance st;
    expect_semi st;
    finish st m C.ErrorTree

  let at_label st = is_ident (nth st 0) && nth st 1 = Token.Colon

  (* `while: for (;;)`: a keyword where a label's name should be. *)
  let keyword_label st k =
    is_keyword k && (not (case_label_first k)) && nth st 1 = Token.Colon

  (* Attributes can come before a label or before a statement, so they are
     looked past. *)
  let at_case_label st =
    match Lookahead.attributes st (position st) with
    | Some after -> case_label_first (kind_at st after)
    | None -> false

  (* What a case of an enum union binds: a name, or `*` and a name. *)
  let case_binding st =
    let opening = current st in
    advance st;
    ignore (eat st Token.Star);
    if is_ident (nth st 0) then advance st
    else expected_name st "a name to bind";
    expect_closing st Token.RParen opening

  (* `.c`, `.c(x)` or `.c( *x)`. No expression starts with a `.`. *)
  let case_pattern st =
    let m = open_ st in
    advance st;
    if is_ident (nth st 0) then advance st else expected_name st "a case name";
    if at st Token.LParen then case_binding st;
    finish st m C.CasePattern

  let label_after_attributes st =
    if not (eat st Token.Case) then advance st
    else if at st Token.Dot then case_pattern st
    else E.expression st

  let case_label st =
    let m = open_ st in
    ignore (Attrs.attributes st);
    label_after_attributes st;
    expect st Token.Colon;
    finish st m C.CaseLabel

  (* An assignment in a list is a node of its own, with no `;`. *)
  let for_item st =
    let start = mark st in
    match E.item st with
    | Assignment_read -> finish st (open_before st start) C.AssignStmt
    | Expression_read -> ()

  let rec for_items st =
    for_item st;
    if eat st Token.Comma then for_items st

  let for_init_list st m =
    for_items st;
    expect st Token.Semi;
    finish st m C.ForList

  let for_step st =
    let m = open_ st in
    for_items st;
    finish st m C.ForList

  (* A statement that starts with a name is a declaration by how it begins,
     and is read once, as what it is. *)
  let declares st =
    match nth st 0 with
    | Token.Ident _ -> Lookahead.begins_declaration st (position st)
    | k -> D.declaration_only_first k

  let for_init st =
    let m = open_ st in
    if at st Token.Semi then empty st m
    else if declares st then
      D.declaration_after_attributes st m ~attributes:Bare ~level:Block_level
    else for_init_list st m

  (* A clause can be empty, and none starts with the `{` of the body. *)
  let clause_end st =
    at st Token.Semi || at st Token.RParen || at st Token.LBrace

  let for_clauses st =
    for_init st;
    if not (clause_end st) then E.expression st;
    expect st Token.Semi;
    if not (clause_end st) then for_step st

  let for_header st =
    let m = open_ st in
    if at st Token.LParen then (
      let opening = current st in
      advance st;
      for_clauses st;
      expect_closing st Token.RParen opening)
    else (
      expected_opening st Token.LParen;
      if not (at st Token.LBrace || stmt_end (nth st 0)) then for_clauses st;
      ignore (eat st Token.RParen));
    finish st m C.ForHeader

  let declared_in_condition st ~declares declaration =
    match (declares, declaration) with
    | Must_not_declare, Some declaration ->
        declaration_in_do_while st (span_of st declaration)
    | Must_not_declare, None | May_declare, (Some _ | None) -> ()

  (* What is in the parentheses of `if`, `switch`, `while` and the `while` of
     a `do`: C2y's selection-header. The tokens of the declaration, when there is one. *)
  let condition st =
    let first = position st in
    match D.header_declaration st with
    | Header_no_declaration ->
        E.expression st;
        None
    | Header_declaration_alone -> Some { first; last = position st }
    | Header_declaration_then_condition ->
        let declaration = { first; last = position st } in
        E.expression st;
        Some declaration

  (* A declaration after a `do` is reported after the `)`, so that an error
     where the declaration ends and the `)` should be is reported once. *)
  let cond_header st ~declares =
    let m = open_ st in
    if at st Token.LParen then (
      let opening = current st in
      advance st;
      let declaration = condition st in
      expect_closing st Token.RParen opening;
      declared_in_condition st ~declares declaration)
    else (
      expected_opening st Token.LParen;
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
    let m = open_ st in
    let attributes = Attrs.attributes st in
    item st m ~attributes

  and item st m ~attributes =
    match (nth st 0, attributes) with
    | Token.Semi, Bare ->
        empty st m;
        Statement_item
    | Token.Ident _, (Attributed | Bare) -> name_item st m ~attributes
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
  and name_item st m ~attributes =
    if nth st 1 = Token.Colon then (
      labeled st m;
      Statement_item)
    else if declares st then declaration st m ~attributes
    else (
      expr_stmt st m;
      Statement_item)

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
    cond_header st ~declares:May_declare;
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
    if at_label st then label_after_defer st (current st).span;
    statement st;
    finish st m C.DeferStmt

  (* `name: while ...`. A label on anything else is reported, and what it is
     on is read as a block item. *)
  and labeled st m =
    let label = current st in
    advance_n st 2;
    if loop_or_switch (nth st 0) then statement st
    else (
      if at_label st then label_on_label st label.span
      else label_not_on_loop st label.span;
      if not (at st Token.RBrace || at_eof st) then ignore (block_item st));
    finish st m C.LabeledStmt

  and switch st m =
    advance st;
    cond_header st ~declares:May_declare;
    if at st Token.LBrace then switch_body st
    else (
      expected_opening st Token.LBrace;
      if at_case_label st then unbraced_switch_body st);
    finish st m C.SwitchStmt

  (* `case` and `default` appear only here, directly inside the braces. *)
  and switch_body st =
    let opening = current st in
    advance st;
    case_clauses st;
    expect_closing st Token.RBrace opening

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
