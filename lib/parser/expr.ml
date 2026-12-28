open Machinery
module C = Cst

module Make (T : Grammar_intf.TYPES) = struct
  open Grammar_intf

  type infix =
    | Binary of { width : int; level : int }
        (** [width] tokens make the operator; a higher [level] binds tighter *)
    | Assignment of { width : int }
    | Conditional
    | Null_coalesce

  let assignment_level = 1
  let conditional_level = 2
  let null_coalesce_level = 3
  let binary level = Some (Binary { width = 1; level })

  (* `>` is always one token. `>>`, `>=` and `>>=` are `>` and `=` tokens with
     nothing between them. The width is how many tokens the operator is: 2 for
     the `>>` of `a >> 1`, and 1 for each `>` of `a > > 1`. *)
  let gt_operator st =
    match (joined st 1 Token.Gt, joined st 1 Token.Eq) with
    | true, _ when joined st 2 Token.Eq -> Assignment { width = 3 }
    | true, _ -> Binary { width = 2; level = 11 }
    | false, true -> Binary { width = 2; level = 10 }
    | false, false -> Binary { width = 1; level = 10 }

  let infix st =
    match nth st 0 with
    | Token.Star | Slash | Percent -> binary 13
    | Plus | Minus -> binary 12
    | Shl -> binary 11
    | Gt -> Some (gt_operator st)
    | Lt | Le -> binary 10
    | EqEq | Ne -> binary 9
    | Amp -> binary 8
    | Caret -> binary 7
    | Bar -> binary 6
    | AmpAmp -> binary 5
    | BarBar -> binary 4
    | QuestionQuestion -> Some Null_coalesce
    | Question -> Some Conditional
    | Eq | StarEq | SlashEq | PercentEq | PlusEq | MinusEq | ShlEq | AmpEq
    | CaretEq | BarEq ->
        Some (Assignment { width = 1 })
    | _ -> None

  let generic_selection st =
    let m = open_ st in
    not_supported_yet st;
    advance st;
    if at st Token.LParen then balanced st;
    close st m C.ErrorTree

  (* What can come after a whole expression. A keyword before one of these was
     meant as a name. *)
  let expr_follower : Token.kind -> bool = function
    | Token.Semi | RParen | RBracket | RBrace | Comma -> true
    | _ -> false

  (* An operand that is not there, as after the `+` of `a + ;`. The error tree
     is empty, so that the `+` still has two sides. In `x = default;` the
     keyword was meant as a name, and goes into the tree. *)
  let missing st =
    let m = open_ st in
    if is_keyword (nth st 0) && expr_follower (nth st 1) then (
      expected_name st "an expression";
      advance st)
    else expected st "an expression";
    close st m C.ErrorTree

  let mixed_string_prefixes st =
    error st ~label:"different prefix"
      ~notes:[ Source.Diagnostic.undecided ]
      "cannot concatenate string literals with different prefixes"

  let range_outside_slice st =
    error st ~label:"not in the brackets of a slice"
      ~notes:[ Help "write a slice as `xs[a..b]`, with either bound optional" ]
      "`..` outside of a slicing expression"

  let sizeof_bare_type st =
    error st ~label:"expected `(`"
      "missing parentheses around the type in `sizeof`"

  let alignof_expression st operand =
    error_at st (span_of st operand) ~label:"not a type"
      "expected a type in `alignof`, found an expression"

  let parenthesised_type st parens =
    error_at st (span_of st parens) ~label:"not an expression"
      ~notes:[ Help "write a compound literal as `(T){ ... }`" ]
      "expected an expression, found a type in parentheses"

  let invalid_operator st span written ~notes =
    error_at st span ~label:"not an operator" ~notes
      (Format.asprintf "invalid operator `%s`" written)

  let arrow_operator st =
    invalid_operator st (current st).span "->"
      ~notes:[ Help "use `.` to access a member through a pointer" ]

  let optional_access st =
    invalid_operator st (current st).span "?."
      ~notes:
        [
          Help
            "check that the pointer is not null first, as in `if (p) p.x;`, or \
             use `p!.x` if it is never null";
        ]

  let assignment_in_expression st =
    error st ~label:"an assignment has no value"
      ~notes:[ Help "make the assignment a statement of its own" ]
      "cannot use an assignment in an expression"

  let comma_operator st =
    invalid_operator st (current st).span ","
      ~notes:[ Help "write the expressions as separate statements" ]

  let type_arguments_without_colons st ~callee =
    error st ~label:"expected `::` before this"
      ~notes:
        [
          Note "in an expression `<` after a name is always less-than";
          Help
            (Format.asprintf "write the type arguments after `::`: `%a::<...>`"
               (pp_spelled st) callee);
        ]
      "type arguments without `::`"

  let string_prefix : Token.kind -> Token.string_prefix option = function
    | Token.String { prefix; text = _ } -> Some prefix
    | _ -> None

  (* Adjacent string literals with one prefix are one literal. *)
  let rec string_run st prefix =
    advance st;
    match string_prefix (nth st 0) with
    | Some next when next = prefix -> string_run st prefix
    | Some _ ->
        mixed_string_prefixes st;
        while is_string (nth st 0) do
          advance st
        done
    | None -> ()

  let literal st =
    let m = open_ st in
    (match string_prefix (nth st 0) with
    | Some prefix -> string_run st prefix
    | None -> advance st);
    close st m C.ELit

  (* What goes on a postfix expression. *)
  let postfix_first : Token.kind -> bool = function
    | Token.LParen | LBracket | Dot | Arrow | PlusPlus | MinusMinus | Bang ->
        true
    | _ -> false

  (* What starts an operand and cannot go on from one: after `(T)` it shows a
     cast, where `(T) - x` and `(T)(x)` are a subtraction and a call. *)
  let operand_only_first : Token.kind -> bool = function
    | Token.Ident _ | Bang | Tilde | Sizeof | Alignof | Generic | Macro_name _
      ->
        true
    | k -> literal_first k

  (* `(T)!x` is a cast. `(p)!`, `(p)! - x` and `(p)!(x)` are not. *)
  let asserts st position =
    kind_at st position = Token.Bang
    && not (operand_only_first (kind_at st (position + 1)))

  let closes_paren k = k = Token.RParen

  (* Whether what is at [position], after `(T)`, makes that a cast or the type
     of a compound literal, whatever `T` is. In `(T)(U)x` it does, as no
     operand follows a call. *)
  let rec shows_type st position =
    match kind_at st position with
    | Token.LBrace -> true
    | LParen -> (
        match Lookahead.type_before st (position + 1) ~stop:closes_paren with
        | Some { shape = Type_only; stop = _ } -> true
        | Some { shape = Name_like | Call_like; stop } ->
            shows_type st (stop + 1)
        | None -> false)
    | k -> operand_only_first k && not (asserts st position)

  let path_expr st =
    let m = open_ st in
    path st;
    if at st Token.ColonColon && nth st 1 = Token.Lt then (
      advance st;
      T.type_args st);
    close st m C.EPath

  (* An operand, then the operators after it whose level is [level] or higher.
     The interface goes through `a + b * c`. *)
  let rec expr_at st level = infix_loop st (unary st) level

  (* An expression that is not an operand of another: `..` after it belongs
     to nothing. A bound of a slice is read with [expr_at]. *)
  and whole st level =
    let e = expr_at st level in
    if at st Token.DotDot then stray_range st e else e

  and stray_range st lhs =
    let m = open_before st lhs in
    range_outside_slice st;
    advance st;
    if expr_first (nth st 0) then ignore (expr_at st assignment_level);
    let e = close st m C.ErrorTree in
    if at st Token.DotDot then stray_range st e else e

  (* [lhs] is the expression so far. An operator after it makes it the left side
     of a new node, which is then the expression so far: in `a - b - c` it is
     `a`, then `a - b`, then `a - b - c`. *)
  and infix_loop st lhs level =
    if at st Token.Lt && type_only_first (nth st 1) then
      infix_loop st (postfix st (misplaced_type_args st lhs)) level
    else infix_operator st lhs level

  (* `f<int>(x)`: no expression starts with a type keyword, so the `<` was
     meant to open type arguments. *)
  and misplaced_type_args st lhs =
    let callee = { first = first_token_position st lhs; last = position st } in
    let m = open_before st lhs in
    type_arguments_without_colons st ~callee;
    T.type_args st;
    close st m C.ErrorTree

  and infix_operator st lhs level =
    match infix st with
    | Some (Binary b) when b.level >= level ->
        infix_loop st (binary_expr st lhs ~width:b.width ~level:b.level) level
    | Some Null_coalesce when null_coalesce_level >= level ->
        infix_loop st (null_coalesce_expr st lhs) level
    | Some Conditional when conditional_level >= level ->
        infix_loop st (conditional st lhs) level
    | Some (Assignment _) when assignment_level >= level ->
        infix_loop st (misplaced_assignment st lhs) level
    | Some (Binary _ | Null_coalesce | Conditional | Assignment _) | None -> lhs

  (* C23's expression. A comma after it would be the comma operator. *)
  and expression_at st =
    let e = whole st assignment_level in
    if at st Token.Comma then comma st e else e

  and comma st lhs =
    let m = open_before st lhs in
    comma_operator st;
    while eat st Token.Comma do
      ignore (whole st conditional_level);
      assignments st
    done;
    close st m C.ErrorTree

  (* The right side takes only what binds tighter, so `a - b - c` nests to the
     left. *)
  and binary_expr st lhs ~width ~level =
    let m = open_before st lhs in
    advance_n st width;
    ignore (expr_at st (level + 1));
    close st m C.EBinary

  and null_coalesce_expr st lhs =
    let m = open_before st lhs in
    advance st;
    ignore (right_operand st null_coalesce_level);
    close st m C.EBinary

  and conditional st lhs =
    let m = open_before st lhs in
    advance st;
    ignore (middle_operand st);
    expect st Token.Colon;
    ignore (right_operand st conditional_level);
    close st m C.ECond

  (* What is between `?` and `:` is as if in parentheses. *)
  and middle_operand st =
    nested st ~too_deep:(fun () -> skip_element st) (fun () -> expression_at st)

  (* `a = b` where an expression must be. It is reported once however many
     assignments are chained, as in `a = b = c`. After a comma that was
     reported, as in `i = 0, j = 0`, [assignments] reads them and reports
     nothing more. *)
  and misplaced_assignment st lhs =
    let m = open_before st lhs in
    assignment_in_expression st;
    assignments st;
    close st m C.ErrorTree

  and assignments st =
    match infix st with
    | Some (Assignment { width }) ->
        advance_n st width;
        ignore (right_operand st conditional_level);
        assignments st
    | Some (Binary _ | Null_coalesce | Conditional) | None -> ()

  (* The operand that makes `a ? b : c ? d : e` and `a ?? b ?? c` nest to the
     right. *)
  and right_operand st level =
    nested st ~too_deep:(fun () -> skip_element st) (fun () -> expr_at st level)

  and unary st = nested_operand st (fun () -> operand st)

  and nested_operand st read =
    nested st ~too_deep:(fun () -> skip_element st) read

  and operand st =
    match nth st 0 with
    | Token.PlusPlus | MinusMinus | Amp | Star | Plus | Minus | Tilde | Bang ->
        let m = open_ st in
        advance st;
        ignore (unary st);
        close st m C.EPrefix
    | k when expr_first k -> postfix st (primary st)
    | _ -> missing st

  (* What [expr_first] holds for and is no prefix operator. *)
  and primary st =
    match nth st 0 with
    | Token.Ident _ -> path_expr st
    | LParen -> paren st
    | LBrace -> braced st
    | Sizeof -> sizeof st
    | Alignof -> alignof st
    | Macro_name _ -> macro_primary st
    | Generic -> generic_selection st
    | k when literal_first k -> literal st
    | _ -> invalid_arg "Expr.primary: not at the start of an expression"

  (* What follows an operand and belongs to it, one after another: `f(x).y[0]`
     is the call, then the member of it, then the element of that. *)
  and postfix st lhs =
    match nth st 0 with
    | Token.LParen -> postfix st (after_call st (call st lhs))
    | LBracket when not (Attrs.at_attributes st) -> postfix st (index st lhs)
    | Dot | Arrow -> postfix st (member st lhs)
    | Question when joined st 1 Token.Dot && is_ident (nth st 2) ->
        postfix st (optional_member st lhs)
    | PlusPlus | MinusMinus | Bang ->
        let m = open_before st lhs in
        advance st;
        postfix st (close st m C.EPostfix)
    | _ -> lhs

  and macro_primary st =
    if Directive.at_removed st then Directive.skip_directive_in_expression st
    else macro st

  (* `#name`, `#name "string"`, `#name(a, T)`. A string or a `(` after the
     name always belongs to it. *)
  and macro st =
    let m = open_ st in
    advance st;
    (match nth st 0 with
    | Token.String _ -> ignore (literal st)
    | Token.LParen -> macro_args st
    | _ -> ());
    close st m C.EMacro

  and macro_args st =
    let m = open_ st in
    delimited st ~close:Token.RParen
      ~first:(fun k -> expr_first k || type_first k)
      ~what:"a macro argument" macro_arg;
    finish st m C.MacroArgs

  and macro_arg st =
    let stop k = k = Token.Comma || k = Token.RParen in
    ignore (T.type_or_expr st ~stop)

  and sizeof st =
    let m = open_ st in
    advance st;
    (match nth st 0 with
    | Token.LParen -> sizeof_parenthesised st
    | k when type_only_first k ->
        sizeof_bare_type st;
        T.type_ st
    | _ -> ignore (unary st));
    close st m C.ESizeof

  (* What follows the parenthesised operand can show that the parentheses
     were only the start of the operand, as in `sizeof (T){ 0 }` and
     `sizeof (x)[0]`: then they are made its first node. *)
  and sizeof_parenthesised st =
    if parenthesised_start st then ignore (postfix st (paren_expr st))
    else
      let parens = mark st in
      let operand = bracketed st (whole_operand ~expression:ignore) in
      match (operand, nth st 0) with
      | (Type_operand | Either_operand), Token.LBrace ->
          ignore (postfix st (compound_literal st (open_before st parens)))
      | Expr_operand, k when k = Token.LBrace || postfix_first k ->
          ignore (postfix st (close st (open_before st parens) C.EParen))
      | (Type_operand | Either_operand | Expr_operand), _ -> ()

  (* `sizeof (x)[0]`: a postfix operator after parentheses that hold what
     could be a type or an expression makes it an expression. *)
  and parenthesised_start st =
    match Lookahead.type_before st (position st + 1) ~stop:closes_paren with
    | Some { shape = Name_like | Call_like; stop } ->
        postfix_first (kind_at st (stop + 1))
    | Some { shape = Type_only; stop = _ } | None -> false

  (* All that is in the parentheses of `sizeof`, `alignof`, `typeof` or
     `alignas`. In `sizeof(a, b)` the comma would be the comma operator.
     Any other expression is given to [expression]. *)
  and whole_operand ~expression st =
    let lhs = mark st and first = position st in
    let operand = T.type_or_expr st ~stop:closes_paren in
    (match operand with
    | Expr_operand when at st Token.Comma -> ignore (comma st lhs)
    | Expr_operand -> expression { first; last = position st }
    | Type_operand | Either_operand -> ());
    operand

  and operand_in_parens st ~expression =
    if at st Token.LParen then ignore (bracketed st (whole_operand ~expression))
    else (
      expected_opening st Token.LParen;
      if type_first (nth st 0) then
        ignore (T.type_or_expr st ~stop:(fun _ -> true)))

  and alignof st =
    let m = open_ st in
    advance st;
    operand_in_parens st ~expression:(alignof_expression st);
    close st m C.EAlignof

  (* `(e)`, or the type of a compound literal, `(T){ ... }`, or of a cast *)
  and paren st =
    match nth st 1 with
    | Token.Ident _ -> paren_name st ~shown:false
    | k when type_only_first k -> paren_type st
    | _ -> paren_expr st

  and paren_expr st =
    let m = open_ st in
    ignore (bracketed st expression_at);
    close st m C.EParen

  (* `(int)`, `(const T)`: what is in the parentheses starts as only a type
     can. *)
  and paren_type st =
    let first = position st in
    let m = open_ st in
    let opening = current st in
    advance st;
    T.type_ st;
    if eat st Token.RParen then after_paren_type st m ~first
    else (
      expect_closing st Token.RParen opening;
      if at st Token.LBrace then compound_literal st m
      else close st m C.ErrorTree)

  (* What is in the parentheses starts with a name. A type there that is
     also an expression is a type only before `{`, and before what only a
     cast would have after it. [shown] says that this is known to be there. *)
  and paren_name st ~shown =
    match Lookahead.type_before st (position st + 1) ~stop:closes_paren with
    | Some { shape = Type_only; stop = _ } -> paren_type st
    | Some { shape = Name_like | Call_like; stop } ->
        if shown || shows_type st (stop + 1) then paren_neutral st ~stop
        else paren_expr st
    | None -> paren_expr st

  (* [shows_type] holds for what is after the `)` at [stop]. *)
  and paren_neutral st ~stop =
    let first = position st in
    let m = open_ st in
    bracketed st T.type_or_expr_node;
    if position st = stop + 1 && at st Token.LParen then (
      ignore (shown_operand st);
      close st m C.ECast)
    else after_paren_type st m ~first

  (* The `(U)x` of `(T)(U)x`. What showed that `(T)` is a cast shows the same
     of `(U)`, so a chain of casts is looked at once and not from each cast. *)
  and shown_operand st =
    nested_operand st (fun () -> postfix st (paren_name st ~shown:true))

  and after_paren_type st m ~first =
    let parens = { first; last = position st } in
    if at st Token.LBrace then compound_literal st m
    else if expr_first (nth st 0) then cast st m
    else (
      parenthesised_type st parens;
      close st m C.ErrorTree)

  and cast st m =
    ignore (unary st);
    close st m C.ECast

  and compound_literal st m =
    ignore (braced st);
    close st m C.ECompound

  and call st lhs =
    let m = open_before st lhs in
    let args = open_ st in
    delimited st ~close:Token.RParen ~first:expr_first ~what:"an argument"
      (fun st -> ignore (whole st assignment_level));
    finish st args C.ArgList;
    close st m C.ECall

  (* `f(a)::name` *)
  and after_call st call =
    if at st Token.ColonColon then (
      let m = open_before st call in
      Undecided.application_in_path st;
      close st m C.ErrorTree)
    else call

  (* `xs[a]` or `xs[a..b]`. Which it is shows after `a`, so the kind comes from
     what was read. *)
  and index st lhs =
    let m = open_before st lhs in
    let kind = bracketed st index_or_slice in
    close st m kind

  and index_or_slice st =
    if not (at st Token.DotDot) then index_or_bound st;
    if eat st Token.DotDot then slice_end st else C.EIndex

  and index_or_bound st =
    let e = expr_at st assignment_level in
    if at st Token.Comma then ignore (comma st e)

  and slice_end st =
    if not (at st Token.RBracket) then ignore (expr_at st assignment_level);
    C.ESlice

  and member st lhs =
    let m = open_before st lhs in
    if at st Token.Arrow then arrow_operator st;
    advance st;
    expect_member_name st;
    close st m C.EMember

  (* `x?.m`, which the language does not have *)
  and optional_member st lhs =
    let m = open_before st lhs in
    optional_access st;
    advance_n st 3;
    close st m C.ErrorTree

  and braced st =
    let m = open_ st in
    delimited st ~trailing_comma:Trailing_allowed ~close:Token.RBrace
      ~first:init_item_first ~what:"an initializer" init_item;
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
    ignore (whole st assignment_level);
    finish st m C.InitItem

  (* `.x[2]` before the `=` of an initializer. *)
  and designators st =
    match nth st 0 with
    | Token.Dot ->
        let m = open_ st in
        advance st;
        expect_member_name st;
        finish st m C.Designator;
        designators st
    | LBracket ->
        let m = open_ st in
        ignore (bracketed st (fun st -> whole st conditional_level));
        finish st m C.Designator;
        designators st
    | _ -> ()

  let macro_invocation st = ignore (macro st)
  let expr st = ignore (whole st assignment_level)
  let expression st = ignore (expression_at st)

  (* The target is read as a conditional-expression, which stops before an
     assignment operator. *)
  let expression_or_assignment_then st ~after =
    let target = whole st conditional_level in
    match infix st with
    | Some (Assignment { width }) ->
        advance_n st width;
        after (whole st assignment_level);
        Assignment_read
    | Some (Binary _ | Null_coalesce | Conditional) | None ->
        after target;
        Expression_read

  let expression_or_assignment_item st =
    expression_or_assignment_then st ~after:ignore

  let expression_or_assignment st =
    expression_or_assignment_then st ~after:(fun e ->
        if at st Token.Comma then ignore (comma st e))

  let parenthesised_operand st = operand_in_parens st ~expression:ignore
  let constant_expr st = ignore (whole st conditional_level)
end
