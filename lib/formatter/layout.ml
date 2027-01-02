open Bracketed

type env = {
  source : string;
  trivia : Trivia.t;
  printed_before : Token.t option;
      (** the token whose comments before it are written already *)
}

(* {1 Tokens and comments} *)

let text env (token : Token.t) = Source.Span.text env.source token.span

let comment_doc (comment : Trivia.comment) =
  if comment.ends_line then Doc.line_comment comment.text
  else Doc.text comment.text

let hardline_if ~blank =
  if blank then Doc.or_blank_line Doc.hardline else Doc.hardline

let is_opening (kind : Token.kind) =
  match kind with LParen | LBracket | LBrace -> true | _ -> false

let is_closing_or_separator (kind : Token.kind) =
  match kind with
  | RParen | RBracket | RBrace | Comma | Semi -> true
  | _ -> false

(* What is before the first comment on a line that a token is on already. *)
let space_after (previous : Token.t option) =
  match previous with
  | Some token when is_opening token.kind -> Doc.empty
  | Some _ | None -> Doc.space

let comments_before env (token : Token.t) =
  let around = Trivia.around env.trivia token in
  let one i (comment : Trivia.comment) =
    let separator =
      if comment.starts_line then
        hardline_if ~blank:(i > 0 && comment.after_blank_line)
      else if i = 0 then space_after around.previous
      else Doc.space
    in
    Doc.concat [ separator; comment_doc comment ]
  in
  let after_last =
    match List.rev around.before with
    | [] -> Doc.empty
    | { ends_line = true; _ } :: _ ->
        hardline_if ~blank:around.blank_line_after_comments
    | { ends_line = false; _ } :: _ ->
        if is_closing_or_separator token.kind then Doc.empty else Doc.space
  in
  Doc.concat [ Doc.concat (List.mapi one around.before); after_last ]

let comments_after env token =
  (Trivia.around env.trivia token).after
  |> List.map (fun comment -> Doc.concat [ Doc.space; comment_doc comment ])
  |> Doc.concat

let same_token (a : Token.t) (b : Token.t) =
  Source.Offset.equal a.span.start b.span.start

let token env token =
  let before =
    match env.printed_before with
    | Some printed when same_token printed token -> Doc.empty
    | Some _ | None -> comments_before env token
  in
  Doc.concat [ before; Doc.text (text env token); comments_after env token ]

(* The comments before [first] and then what [layout] gives. The comments are
   outside of any group that [layout] makes, so that they do not break it:

     // Nothing to do.
     if (done) return; *)
let with_comments_first env first layout =
  match env.printed_before with
  | Some printed when same_token printed first -> layout env
  | Some _ | None ->
      Doc.concat
        [
          comments_before env first;
          layout { env with printed_before = Some first };
        ]

(* {1 What is between two pieces} *)

type separator = Tight | Spaced | Breakable

(* Whether two tokens would be read as something else with no space between
   them, as the two of - -x. What was written so in the source is fine. *)
let need_space env (left : Token.t) (right : Token.t) =
  match right.spacing with
  | Joined -> false
  | Spaced -> (
      match (Lexer.run (text env left ^ text env right)).tokens with
      | [ l; r; { kind = Eof; _ } ] ->
          not (l.kind = left.kind && r.kind = right.kind)
      | _ -> true)

let separator_doc env separator ~left ~right =
  match separator with
  | Tight ->
      if need_space env (last_token left) (first_token right) then Doc.space
      else Doc.empty
  | Spaced -> Doc.space
  | Breakable -> Doc.line

let is_qualifier : Token.kind -> bool = function
  | Const | Volatile | Restrict | Atomic -> true
  | _ -> false

(* const int* const p: a qualifier after a suffix has a space before it. *)
let in_type left right =
  match (left, right) with
  | _, Token right when is_qualifier right.kind -> Spaced
  | ( Token left,
      Tree { kind = PointerSuffix | OptionalSuffix | ArraySuffix | FnSuffix; _ }
    )
    when is_qualifier left.kind ->
      Tight
  | Token left, _ when is_qualifier left.kind -> Spaced
  | _ -> Tight

(* An operator can be several tokens, as >>= is, with no space in it. *)
let in_assignment left right =
  match (left, right) with
  | _, Token { kind = Semi; _ } | Token _, Token _ -> Tight
  | _ -> Spaced

let in_sizeof _ right =
  match right with
  | Brackets _ | Tree { kind = EParen; _ } -> Tight
  | Token _ | Tree _ -> Spaced

let in_macro _ right =
  match right with
  | Tree { kind = MacroArgs; _ } -> Tight
  | Token _ | Tree _ | Brackets _ -> Spaced

let in_header _ right =
  match right with
  | Token { kind = Semi; _ } -> Tight
  | Token _ | Tree _ | Brackets _ -> Breakable

let in_label left right =
  match (left, right) with
  | _, Token { kind = Colon | Semi; _ } -> Tight
  | _ -> Spaced

let in_initializer left right =
  match (left, right) with
  | Tree { kind = Designator; _ }, Tree { kind = Designator; _ } -> Tight
  | _ -> Spaced

let in_declaration left right =
  match (left, right) with
  | _, Token { kind = Comma | Semi | ColonColon; _ }
  | Token { kind = ColonColon; _ }, _
  | _, Tree { kind = TypeParams | ParamList | FunctorParams; _ } ->
      Tight
  | _ -> Spaced

let separator (kind : Cst.kind) =
  match kind with
  | Type -> in_type
  | AssignStmt -> in_assignment
  | ESizeof -> in_sizeof
  | EMacro -> in_macro
  | CondHeader | ForHeader -> in_header
  | CaseLabel | ModuleCase | LabeledStmt -> in_label
  | InitItem -> in_initializer
  | TypeDef | VarDecl | Variable | FnDecl | Param | ModuleDecl | ModuleTypeDecl
  | FunctorParam | ModuleAscription | TypeBinding | MeSwitch | UsingDecl
  | TyBasic | TyStruct | TyEnum | TyEnumUnion | TyTag | Member
  | MemberDeclarator | Enumerator | ReturnStmt | ExprStmt | SwitchStmt
  | BreakStmt | ContinueStmt | ForList | IfStmt | WhileStmt | DoStmt | ForStmt
  | LoopStmt | DeferStmt ->
      in_declaration
  | File | ErrorTree | TypeParams | TypeParam | ParamList | Variadic
  | StaticAssert | MacroDecl | AttrDecl | ModuleBody | FunctorParams | MtPath
  | MtWith | MtBody | TypeBindings | MePath | MeApply | ModuleArgs | UsingNames
  | AttrSpec | Attr | AttrArgs | Alignas | TyName | Path | TypeArgs | AutoArg
  | TyTypeof | MemberList | EnumeratorList | PointerSuffix | OptionalSuffix
  | ArraySuffix | FnSuffix | TypeOrExpr | NeutralIndex | NeutralArgs | Block
  | EmptyStmt | CaseClause | CasePattern | ELit | EPath | EParen | EPrefix
  | EPostfix | EBinary | ECond | ECall | ArgList | EIndex | ESlice | EAlignof
  | ECompound | ECast | EMember | MacroArgs | EBraced | Designator ->
      fun _ _ -> Tight

(* Attributes can be before a node of any kind, and after parameters. The name of
   a function has parameters with a space after them, `int f(int n) [[a]];`, and a
   type has none, `int(int)[[a]]* f;`. *)
let separator_around_attributes (kind : Cst.kind) left right =
  match (left, right) with
  | Tree { kind = AttrSpec; _ }, (Tree _ | Brackets _) -> Spaced
  | Tree { kind = AttrSpec; _ }, Token { kind; _ } when kind <> Semi -> Spaced
  | _, Tree { kind = AttrSpec; _ } when kind = ParamList -> Spaced
  | _ -> separator kind left right

(* {1 Helpers over trees} *)

let angles (kind : Cst.kind) =
  match kind with
  | TypeParams | TypeArgs | TypeBindings -> Angle_brackets
  | _ -> Operators

let pieces_of (tree : Cst.t) = pieces (angles tree.kind) tree.children

let is_simple_statement (kind : Cst.kind) =
  match kind with
  | ReturnStmt | ExprStmt | AssignStmt | BreakStmt | ContinueStmt | EmptyStmt ->
      true
  | _ -> false

(* What is in brackets, item by item. *)
type item = { pieces : piece list; comma : Token.t option }

let split_at_commas pieces =
  let finish acc comma items =
    match (acc, comma) with
    | [], None -> items
    | acc, comma -> { pieces = List.rev acc; comma } :: items
  in
  let acc, items =
    pieces
    |> List.fold ~init:([], []) (fun (acc, items) -> function
      | Token ({ kind = Comma; _ } as comma) ->
          ([], finish acc (Some comma) items)
      | piece -> (piece :: acc, items))
  in
  List.rev (finish acc None items)

(* How the inside of brackets is laid out. *)
type inside =
  | One_line_if_it_fits of Doc.t
      (** a group, with this line inside each bracket *)
  | Always_broken

(* A chain of binary operators of one level: the first operand, and each other
   with the operator before it. *)
type chain = { first : piece; rest : (Token.t list * piece) list }

let operator_and_sides (tree : Cst.t) =
  let operands, operator =
    tree.children
    |> List.partition_map (function
      | Cst.Tree operand -> Either.Left operand
      | Cst.Token token -> Either.Right token)
  in
  match operands with
  | [ left; right ] -> (left, operator, right)
  | _ -> invalid_arg "Layout: a binary operator without two operands"

(* How tightly the operator that [tokens] make binds. *)
let level (tokens : Token.t list) =
  let joined =
    let tokens = Array.of_list tokens in
    fun n kind ->
      n < Array.length tokens
      && tokens.(n).kind = kind
      && tokens.(n).spacing = Joined
  in
  match tokens with
  | [] -> invalid_arg "Layout: a binary operator without a token"
  | first :: _ -> (
      match Infix.read first.kind ~joined with
      | Some operator -> Infix.level operator
      | None -> invalid_arg "Layout: not a binary operator")

(* ?? groups to the right and every other operator to the left, so a chain goes
   down one side only. *)
let chain (tree : Cst.t) =
  let chain_level =
    let _, operator, _ = operator_and_sides tree in
    level operator
  in
  let same_level (tree : Cst.t) =
    match tree.kind with
    | EBinary ->
        let _, operator, _ = operator_and_sides tree in
        level operator = chain_level
    | _ -> false
  in
  let rec leftwards tree rest =
    let left, operator, right = operator_and_sides tree in
    let rest = rightwards operator right rest in
    if same_level left then leftwards left rest else { first = Tree left; rest }
  and rightwards operator right rest =
    if same_level right then
      let left, next, right = operator_and_sides right in
      (operator, Tree left) :: rightwards next right rest
    else (operator, Tree right) :: rest
  in
  leftwards tree []

(* Whether an `if` is after an `else`. The statement of such a one is never on
   its line, as those before it are not. *)
type place = Alone | Part_of_chain

(* {1 The layout} *)

let rec piece env ~(kind : Cst.kind) = function
  | Token t -> token env t
  | Tree { kind = MemberList; children; _ } when kind = TyEnumUnion ->
      enum_union_members env children
  | Tree { kind = IfStmt; children; _ } when kind = IfStmt ->
      with_bodies env ~kind Part_of_chain (pieces Operators children)
  | Tree tree -> node env tree
  | Brackets { opening; inner; closing } ->
      brackets env ~kind ~opening ~inner ~closing

(* The pieces in a row, with what [separator] says between them. *)
and row env ~kind pieces =
  let step (docs, left) right =
    let doc =
      match left with
      | None -> piece env ~kind right
      | Some left -> (
          match separator_around_attributes kind left right with
          | (Tight | Spaced) as separator ->
              Doc.concat
                [
                  separator_doc env separator ~left ~right;
                  piece env ~kind right;
                ]
          | Breakable ->
              Doc.concat
                [
                  Doc.line;
                  with_comments_first env (first_token right) (fun env ->
                      piece env ~kind right);
                ])
    in
    (doc :: docs, Some right)
  in
  let docs, _ = List.fold ~init:([], None) step pieces in
  Doc.concat (List.rev docs)

and node env (tree : Cst.t) =
  let kind = tree.kind in
  match kind with
  | ErrorTree -> invalid_arg "Layout.file: there is an error in the tree"
  | File -> items env (List.map (fun piece -> [ piece ]) (pieces_of tree))
  | AttrSpec | AttrArgs -> as_written env (Cst.Tokens.of_tree tree)
  | VarDecl | Member | ForList -> comma_separated env ~kind (pieces_of tree)
  | FnDecl -> function_ env tree
  | ELit -> literal env (pieces_of tree)
  | EBinary -> binary env ~continued:Doc.nest tree
  | ECond -> conditional env (pieces_of tree)
  | CaseClause -> case_clause env (pieces_of tree)
  | IfStmt | WhileStmt | DoStmt | ForStmt | LabeledStmt ->
      with_bodies env ~kind Alone (pieces_of tree)
  | _ -> row env ~kind (pieces_of tree)

(* Attributes can hold any tokens, so only their spaces are made even. *)
and as_written env tokens =
  let one i (t : Token.t) =
    let before =
      match t.spacing with
      | Spaced when i > 0 -> Doc.space
      | Spaced | Joined -> Doc.empty
    in
    Doc.concat [ before; token env t ]
  in
  Doc.concat (List.mapi one tokens)

(* int a = 1, b = 2; is a group, whose lines are after the commas. *)
and comma_separated env ~kind pieces =
  match split_at_commas pieces with
  | [] | [ _ ] -> row env ~kind pieces
  | first :: rest ->
      let one { pieces; comma } =
        let row env = row env ~kind pieces in
        let row =
          match pieces with
          | [] -> Doc.empty
          | first :: _ -> with_comments_first env (first_token first) row
        in
        Doc.concat [ row; comma_doc env comma ]
      in
      let rest =
        List.map (fun item -> Doc.concat [ Doc.line; one item ]) rest
      in
      Doc.group (Doc.concat [ one first; Doc.nest (Doc.concat rest) ])

and comma_doc env = function Some comma -> token env comma | None -> Doc.empty

(* Items below each other, with the empty lines that the source has between
   them. *)
and items ?(line = Doc.hardline) ?(kind = Cst.File) env pieces =
  let one i pieces =
    match pieces with
    | [] -> Doc.empty
    | first :: _ ->
        let first = first_token first in
        let line =
          if i = 0 then Doc.empty
          else if (Trivia.around env.trivia first).blank_line_before then
            Doc.or_blank_line line
          else line
        in
        Doc.concat
          [
            line;
            with_comments_first env first (fun env -> row env ~kind pieces);
          ]
  in
  Doc.concat (List.mapi one pieces)

(* The opening bracket, [body], and the closing one. The comments before the
   closing bracket are a part of the body. *)
and enclosed env ~line ~opening ~body ~closing =
  let around = Trivia.around env.trivia closing in
  let before_comments =
    match around.before with
    | { starts_line = true; after_blank_line = true; _ } :: _ ->
        Doc.or_blank_line Doc.hardline
    | _ -> Doc.empty
  in
  Doc.concat
    [
      token env opening;
      Doc.nest
        (Doc.concat
           [ line; body; before_comments; comments_before env closing ]);
      line;
      token { env with printed_before = Some closing } closing;
    ]

and is_empty env ~inner ~closing =
  match (inner, (Trivia.around env.trivia closing).before) with
  | [], [] -> true
  | _ -> false

and brackets env ~(kind : Cst.kind) ~opening ~inner ~closing =
  if is_empty env ~inner ~closing then
    Doc.concat [ token env opening; token env closing ]
  else
    match (kind, inner) with
    | (Block | ModuleBody | SwitchStmt), _ ->
        braced_items env Always_broken ~opening ~inner ~closing
    | MeSwitch, _ when opening.kind = LBrace ->
        braced_items env Always_broken ~opening ~inner ~closing
    | MtBody, ([] | [ _ ]) | MemberList, _ ->
        braced_items env (One_line_if_it_fits Doc.line) ~opening ~inner ~closing
    | MtBody, _ -> braced_items env Always_broken ~opening ~inner ~closing
    | ( (EParen | CondHeader),
        [ (Tree ({ kind = EBinary; _ } as tree) as inside) ] ) ->
        let body =
          with_comments_first env (first_token inside) (fun env ->
              binary env ~continued:Fun.id tree)
        in
        Doc.group (enclosed env ~line:Doc.softline ~opening ~body ~closing)
    | (EBraced | EnumeratorList), _ ->
        list env ~kind ~line:Doc.line ~opening ~inner ~closing
    | _ -> list env ~kind ~line:Doc.softline ~opening ~inner ~closing

and braced_items env inside ~opening ~inner ~closing =
  let line, close =
    match inside with
    | One_line_if_it_fits line -> (line, Doc.group)
    | Always_broken -> (Doc.hardline, Fun.id)
  in
  let body = items env ~line (List.map (fun piece -> [ piece ]) inner) in
  close (enclosed env ~line ~opening ~body ~closing)

(* Each on its own line, as the cases of a `switch` over them are. *)
and enum_union_members env children =
  match pieces Operators children with
  | [ Brackets { opening; inner; closing } ] ->
      braced_items env Always_broken ~opening ~inner ~closing
  | _ -> invalid_arg "Layout: members without braces"

(* Items with commas. A comma after the last one breaks the list. *)
and list env ~kind ~line ~opening ~inner ~closing =
  let elements = split_at_commas inner in
  let line =
    match List.rev elements with
    | { comma = Some _; _ } :: _ -> Doc.hardline
    | { comma = None; _ } :: _ | [] -> line
  in
  let one i { pieces; comma } =
    match pieces with
    | [] -> comma_doc env comma
    | first :: _ ->
        let first = first_token first in
        let blank =
          opening.kind = LBrace
          && (Trivia.around env.trivia first).blank_line_before
        in
        let before =
          if i = 0 then Doc.empty
          else if blank then Doc.or_blank_line Doc.line
          else Doc.line
        in
        Doc.concat
          [
            before;
            with_comments_first env first (fun env -> row env ~kind pieces);
            comma_doc env comma;
          ]
  in
  let body = Doc.concat (List.mapi one elements) in
  Doc.group (enclosed env ~line ~opening ~body ~closing)

(* {2 Expressions} *)

(* [continued] indents the lines after the first. In parentheses the operands
   are below each other already. *)
and binary env ~continued tree =
  let { first; rest } = chain tree in
  let one (operator, operand) =
    Doc.concat
      [
        Doc.line;
        Doc.concat (List.map (token env) operator);
        Doc.space;
        piece env ~kind:EBinary operand;
      ]
  in
  Doc.group
    (Doc.concat
       [
         piece env ~kind:EBinary first;
         continued (Doc.concat (List.map one rest));
       ])

and conditional env pieces =
  let one = function
    | Token _ as sign ->
        Doc.concat [ Doc.line; piece env ~kind:ECond sign; Doc.space ]
    | (Tree _ | Brackets _) as operand -> piece env ~kind:ECond operand
  in
  Doc.group (Doc.nest (Doc.concat (List.map one pieces)))

(* Several strings next to each other are one literal. *)
and literal env pieces =
  let one i string =
    Doc.concat
      [ (if i = 0 then Doc.empty else Doc.line); piece env ~kind:ELit string ]
  in
  Doc.group (Doc.nest (Doc.concat (List.mapi one pieces)))

(* {2 Functions and statements} *)

and function_ env (tree : Cst.t) =
  let one_line =
    match List.rev tree.children with
    | Tree
        { kind = Block; children = [ Token _; Tree { kind; _ }; Token _ ]; _ }
      :: _ ->
        is_simple_statement kind
    | _ -> false
  in
  let kind = tree.kind in
  match List.rev (pieces_of tree) with
  | Tree ({ kind = Block; _ } as block) :: header when one_line ->
      Doc.group
        (Doc.concat
           [
             row env ~kind (List.rev header);
             Doc.space;
             one_line_block env block;
           ])
  | _ -> row env ~kind (pieces_of tree)

(* The lines of this block are in the group of the whole function. *)
and one_line_block env block =
  match pieces_of block with
  | [ Brackets { opening; inner; closing } ] ->
      let body = items env (List.map (fun piece -> [ piece ]) inner) in
      enclosed env ~line:Doc.line ~opening ~body ~closing
  | _ -> invalid_arg "Layout: a block without braces"

(* A statement in another, with the line before it. *)
and body env (statement : Cst.t) ~line =
  let first = first_token (Tree statement) in
  Doc.nest
    (Doc.concat
       [ line; with_comments_first env first (fun env -> node env statement) ])

(* The statements with others in them. The else after a block is on the line of
   its brace, and so is the while of a do:

     if (a) {            if (a)
         f();                f();
     } else {            else
         g();                g();
     } *)
and with_bodies env ~kind place pieces =
  let is_body = function
    | Tree { kind = AttrSpec | CondHeader | ForHeader; _ } -> false
    | Tree _ -> true
    | Token _ | Brackets _ -> false
  in
  let one_line =
    match (place, (kind : Cst.kind), List.filter is_body pieces) with
    | Alone, (IfStmt | WhileStmt | ForStmt), [ Tree { kind; _ } ] ->
        is_simple_statement kind
    | _ -> false
  in
  let one left right =
    match (left, right) with
    | Token { kind = Else; _ }, Tree { kind = IfStmt; _ }
    | _, Tree { kind = Block; _ } ->
        Doc.concat [ Doc.space; piece env ~kind right ]
    | Token { kind = Colon; _ }, Tree _ ->
        Doc.concat [ Doc.space; piece env ~kind right ]
    | _, Tree statement when is_body right ->
        body env statement ~line:(if one_line then Doc.line else Doc.hardline)
    | Tree { kind = Block; _ }, _ ->
        Doc.concat [ Doc.space; piece env ~kind right ]
    | Tree _, Token { kind = Else | While; _ } when is_body left ->
        Doc.concat [ Doc.hardline; piece env ~kind right ]
    | _ ->
        Doc.concat
          [
            separator_doc env
              (match right with
              | Token { kind = Semi | Colon; _ } -> Tight
              | Token _ | Tree _ | Brackets _ -> Spaced)
              ~left ~right;
            piece env ~kind right;
          ]
  in
  let rec go left = function
    | [] -> []
    | right :: rest -> one left right :: go right rest
  in
  let whole =
    match pieces with
    | [] -> Doc.empty
    | first :: rest -> Doc.concat (piece env ~kind first :: go first rest)
  in
  if one_line then Doc.group whole else whole

and case_clause env pieces =
  let is_label = function
    | Tree { kind = CaseLabel; _ } -> true
    | Tree _ | Token _ | Brackets _ -> false
  in
  let labels, statements = List.partition is_label pieces in
  let each = List.map (fun piece -> [ piece ]) in
  match statements with
  | [] -> items env (each labels)
  | [ Tree { kind = Block; _ } ] ->
      Doc.concat
        [
          items env (each labels);
          Doc.space;
          row env ~kind:CaseClause statements;
        ]
  | [ Tree ({ kind; _ } as statement) ] when is_simple_statement kind ->
      Doc.group
        (Doc.concat
           [
             items env ~line:Doc.line (each labels);
             body env statement ~line:Doc.line;
           ])
  | _ ->
      Doc.concat
        [
          items env (each labels);
          Doc.nest (Doc.concat [ Doc.hardline; items env (each statements) ]);
        ]

let file ~source trivia tree ~eof =
  let env = { source; trivia; printed_before = None } in
  let around = Trivia.around trivia eof in
  let before_comments =
    match around.before with
    | { after_blank_line = true; _ } :: _ -> Doc.or_blank_line Doc.hardline
    | _ -> Doc.empty
  in
  Doc.concat [ node env tree; before_comments; comments_before env eof ]
