open Machinery
module C = Cst

(* A deliberately small expression parser: what initializers, array lengths,
   enumerator values, bit-field widths and `return` need. *)
module Make (T : Grammar_intf.TYPES) = struct
  type infix =
    | Binary of { width : int; level : int }
        (** [width] tokens make the operator; a higher [level] binds tighter *)
    | Assignment of { width : int }
    | Conditional

  let assignment_level = 1
  let conditional_level = 2
  let binary level = Some (Binary { width = 1; level })

  (* `>` is always one token. `>>`, `>=` and `>>=` are `>` and `=` tokens with
     nothing between them. *)
  let gt_operator st =
    match (joined st 1 Token.Gt, joined st 1 Token.Eq) with
    | true, _ when joined st 2 Token.Eq -> Assignment { width = 3 }
    | true, _ -> Binary { width = 2; level = 10 }
    | false, true -> Binary { width = 2; level = 9 }
    | false, false -> Binary { width = 1; level = 9 }

  let infix st =
    match nth st 0 with
    | Token.Star | Slash | Percent -> binary 12
    | Plus | Minus -> binary 11
    | Shl -> binary 10
    | Gt -> Some (gt_operator st)
    | Lt | Le -> binary 9
    | EqEq | Ne -> binary 8
    | Amp -> binary 7
    | Caret -> binary 6
    | Bar -> binary 5
    | AmpAmp -> binary 4
    | BarBar -> binary 3
    | Question -> Some Conditional
    | Eq | StarEq | SlashEq | PercentEq | PlusEq | MinusEq | ShlEq | AmpEq
    | CaretEq | BarEq ->
        Some (Assignment { width = 1 })
    | _ -> None

  (* The one place that says an expression form is not parsed yet: `sizeof`,
     `alignof` and macro invocations. The next step replaces it. *)
  let unsupported_expression st =
    let m = open_ st in
    not_implemented_yet st;
    advance st;
    if at st Token.LParen then balanced st;
    close st m C.ErrorTree

  let generic_selection st =
    let m = open_ st in
    not_supported_yet st;
    advance st;
    if at st Token.LParen then balanced st;
    close st m C.ErrorTree

  let missing st =
    let m = open_ st in
    expected st "an expression";
    close st m C.ErrorTree

  (* Adjacent string literals are one literal. *)
  let literal st =
    let m = open_ st in
    if is_string (nth st 0) then
      while is_string (nth st 0) do
        advance st
      done
    else advance st;
    close st m C.ELit

  (* `a::b`, and `a::b::<T>` with explicit type arguments. *)
  let path_expr st =
    let m = open_ st in
    path st;
    if at st Token.ColonColon && nth st 1 = Token.Lt then (
      advance st;
      T.type_args st);
    close st m C.EPath

  let rec expr_at st level = infix_loop st (unary st) level

  and infix_loop st lhs level =
    match infix st with
    | Some (Binary b) when b.level >= level ->
        infix_loop st (binary_expr st lhs ~width:b.width ~level:b.level) level
    | Some Conditional when conditional_level >= level ->
        infix_loop st (conditional st lhs) level
    | Some (Assignment a) when assignment_level >= level ->
        infix_loop st (assignment st lhs ~width:a.width) level
    | Some (Binary _ | Conditional | Assignment _) | None -> lhs

  and binary_expr st lhs ~width ~level =
    let m = open_before st lhs in
    advance_n st width;
    ignore (expr_at st (level + 1));
    close st m C.EBinary

  and conditional st lhs =
    let m = open_before st lhs in
    advance st;
    ignore (expr_at st assignment_level);
    expect st Token.Colon;
    ignore (expr_at st conditional_level);
    close st m C.ECond

  and assignment st lhs ~width =
    let m = open_before st lhs in
    advance_n st width;
    ignore (expr_at st assignment_level);
    close st m C.EAssign

  and unary st =
    match nth st 0 with
    | Token.PlusPlus | MinusMinus | Amp | Star | Plus | Minus | Tilde | Bang ->
        let m = open_ st in
        advance st;
        ignore (unary st);
        close st m C.EPrefix
    | _ -> postfix st (primary st)

  and primary st =
    match nth st 0 with
    | Token.Ident _ -> path_expr st
    | LParen -> paren st
    | LBrace -> braced st
    | Sizeof | Alignof | Macro_name _ -> unsupported_expression st
    | Generic -> generic_selection st
    | k when literal_first k -> literal st
    | _ -> missing st

  and postfix st lhs =
    match nth st 0 with
    | Token.LParen -> postfix st (call st lhs)
    | LBracket -> postfix st (index st lhs)
    | Dot | QuestionDot -> postfix st (member st lhs)
    | PlusPlus | MinusMinus ->
        let m = open_before st lhs in
        advance st;
        postfix st (close st m C.EPostfix)
    | _ -> lhs

  and paren st =
    let m = open_ st in
    let opening = current st in
    advance st;
    ignore (expr_at st assignment_level);
    expect_closing st Token.RParen opening;
    close st m C.EParen

  and call st lhs =
    let m = open_before st lhs in
    let args = open_ st in
    delimited st ~close:Token.RParen ~first:expr_first ~what:"an argument"
      (fun st -> ignore (expr_at st assignment_level));
    finish st args C.ArgList;
    close st m C.ECall

  and index st lhs =
    let m = open_before st lhs in
    let opening = current st in
    advance st;
    ignore (expr_at st assignment_level);
    expect_closing st Token.RBracket opening;
    close st m C.EIndex

  and member st lhs =
    let m = open_before st lhs in
    advance st;
    if is_ident (nth st 0) then advance st else expected_name st "a member name";
    close st m C.EField

  (* `{ 1, 2 }`, `{ .x = 1, [0] = 2 }` *)
  and braced st =
    let m = open_ st in
    delimited st ~close:Token.RBrace ~first:init_item_first
      ~what:"an initializer" init_item;
    close st m C.EBraced

  and init_item_first k =
    match k with Token.Dot | LBracket -> true | _ -> expr_first k

  and init_item st =
    let m = open_ st in
    (match nth st 0 with
    | Token.Dot | LBracket ->
        designators st;
        expect st Token.Eq
    | _ -> ());
    ignore (expr_at st assignment_level);
    finish st m C.InitItem

  and designators st =
    match nth st 0 with
    | Token.Dot ->
        let m = open_ st in
        advance st;
        if is_ident (nth st 0) then advance st
        else expected_name st "a member name";
        finish st m C.Designator;
        designators st
    | LBracket ->
        let m = open_ st in
        let opening = current st in
        advance st;
        ignore (expr_at st conditional_level);
        expect_closing st Token.RBracket opening;
        finish st m C.Designator;
        designators st
    | _ -> ()

  let expr st = ignore (expr_at st assignment_level)
  let constant_expr st = ignore (expr_at st conditional_level)
end
