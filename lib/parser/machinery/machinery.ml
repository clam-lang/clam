open Source
module C = Cst

exception Stuck of string

(* Raised by [error] inside an attempt and caught by that attempt, with the
   position of the token the attempt had reached. *)
exception Backtrack of int

type event =
  | Open of C.kind option  (** [None] until the node is closed *)
  | Wrap of { kind : C.kind option; wraps : int }
      (** an [Open] that takes effect earlier, before the event at [wraps] or
          before that event's wrappers *)
  | Close
  | Advance
  | Splice of { children : C.child list; tokens : int }
      (** nodes built earlier, and how many tokens they hold *)

type mark = int

(* What a memoised parser is asked for at a token position. *)
type rule = Bracketed_expr | Index_or_bound

type memo =
  | Parsed of { children : C.child list; stop : int }
  | Failed of { reached : int }  (** it reports an error, at this token *)

module Positions = Hashtbl.Make (Int)

(* What each rule gave, by the position of the token it was asked for at. *)
type memos = {
  bracketed_exprs : memo Positions.t;
  indexes_or_bounds : memo Positions.t;
}

type speculation =
  | Reporting
  | Speculating  (** in an attempt: an error ends it *)
  | Shielded  (** in an attempt that [commit] must not reach *)

(* An error and the token or tokens it is about, which is not always where it
   is shown. *)
type reported = { about : Span.t; diagnostic : Diagnostic.t }

type state = {
  tokens : Token.t array;
  closings : int option array;
      (** for each opening bracket, the bracket that closes it *)
  mutable pos : int;
  mutable fuel : int;
  events : event Dynarray.t;
  wrappers : int option Dynarray.t;
      (** for each event, the [Wrap] that opens just before it *)
  mutable diagnostics : reported list;
  mutable speculation : speculation;
  mutable enclosing : speculation;
      (** in an attempt, what holds outside it, which [commit] goes back to *)
  mutable depth : int;
  mutable overflowed : bool;
      (** too deep, and reported: said once until a level is left *)
  mutable floor : int;
      (** the lowest [depth] since a token was last consumed *)
  memo : memos;
}

type checkpoint = {
  saved_pos : int;
  saved_events : int;
  saved_diagnostics : reported list;
  saved_fuel : int;
  saved_overflowed : bool;
  saved_floor : int;
}

type range = { first : int; last : int }
type missing_comma = Next_element | End_of_list
type emptiness = May_be_empty | Not_empty
type trailing_comma = Trailing_allowed | Trailing_rejected

let max_fuel = 256

type bracket = Round | Square | Curly
type side = Opening of bracket | Closing of bracket

let side : Token.kind -> side option = function
  | Token.LParen -> Some (Opening Round)
  | RParen -> Some (Closing Round)
  | LBracket -> Some (Opening Square)
  | RBracket -> Some (Closing Square)
  | LBrace -> Some (Opening Curly)
  | RBrace -> Some (Closing Curly)
  | _ -> None

(* A closing bracket closes the nearest open bracket of its kind, and the
   brackets left open inside that one are given up, as they are when
   skipping. Each kind has its own stack, so this is linear in the tokens. *)
let closings tokens =
  let closings = Array.make (Array.length tokens) None in
  let round = Stack.create ()
  and square = Stack.create ()
  and curly = Stack.create () in
  let open_ = function Round -> round | Square -> square | Curly -> curly in
  let rec give_up ~after stack =
    match Stack.top_opt stack with
    | Some inner when inner > after ->
        ignore (Stack.pop stack);
        give_up ~after stack
    | Some _ | None -> ()
  in
  let close bracket position =
    Stack.pop_opt (open_ bracket)
    |> Option.iter (fun opening ->
        closings.(opening) <- Some position;
        List.iter (give_up ~after:opening) [ round; square; curly ])
  in
  tokens
  |> Array.iteri (fun position (t : Token.t) ->
      match side t.kind with
      | Some (Opening bracket) -> Stack.push position (open_ bracket)
      | Some (Closing bracket) -> close bracket position
      | None -> ());
  closings

let make tokens =
  let tokens =
    match List.rev tokens with
    | { Token.kind = Eof; _ } :: _ -> tokens
    | last :: _ -> tokens @ [ Token.eof ~line:1 ~col:0 last.span.stop ]
    | [] -> [ Token.eof ~line:1 ~col:0 0 ]
  in
  let tokens = Array.of_list tokens in
  {
    tokens;
    closings = closings tokens;
    pos = 0;
    fuel = max_fuel;
    events = Dynarray.create ();
    wrappers = Dynarray.create ();
    diagnostics = [];
    speculation = Reporting;
    enclosing = Reporting;
    depth = 0;
    overflowed = false;
    floor = 0;
    memo =
      {
        bracketed_exprs = Positions.create 16;
        indexes_or_bounds = Positions.create 16;
      };
  }

let diagnostics st =
  List.rev_map (fun reported -> reported.diagnostic) st.diagnostics

(* Lookahead burns fuel; consuming a token refills it. So does leaving a level
   of nesting for the first time since a token was consumed: a deep nest that
   ends in an error looks at the same token at every level on the way out. *)

let refuel st =
  st.fuel <- max_fuel;
  st.floor <- st.depth

(* The file ends with one end-of-file token, which is never consumed, so
   looking past it sees it again. *)
let token st k =
  let last = Array.length st.tokens - 1 in
  if st.pos > last then invalid_arg "Machinery.token: past the end of the file";
  st.tokens.(min (st.pos + k) last)

let nth st k =
  if st.fuel = 0 then
    raise (Stuck (Format.asprintf "parser made no progress at token %d" st.pos));
  st.fuel <- st.fuel - 1;
  (token st k).kind

(* Looking at a position burns no fuel: a scan that reads nothing ends by
   itself. *)
let kind_at st position =
  st.tokens.(min position (Array.length st.tokens - 1)).kind

let closing st position =
  if position < Array.length st.closings then st.closings.(position) else None

let current st = st.tokens.(st.pos)
let previous st = if st.pos = 0 then None else Some st.tokens.(st.pos - 1).kind
let position st = st.pos
let at st k = nth st 0 = k
let at_eof st = at st Token.Eof

let joined st k kind =
  let t = token st k in
  t.kind = kind && match t.spacing with Joined -> true | Spaced -> false

let emit st event =
  Dynarray.add_last st.events event;
  Dynarray.add_last st.wrappers None

let truncate st length =
  Dynarray.truncate st.events length;
  Dynarray.truncate st.wrappers length

let advance st =
  if not (at_eof st) then (
    emit st Advance;
    st.pos <- st.pos + 1;
    refuel st)

let advance_n st n =
  for _ = 1 to n do
    advance st
  done

let open_ st : mark =
  let m = Dynarray.length st.events in
  emit st (Open None);
  m

(* The wrapper of the event at [i]. One that a rollback removed is seen for
   what it is, as the event in its place does not wrap [i]. *)
let wrapper st i =
  match Dynarray.get st.wrappers i with
  | Some w when w < Dynarray.length st.events -> (
      match Dynarray.get st.events w with
      | Wrap { wraps; kind = _ } when wraps = i -> Some w
      | Wrap _ | Open _ | Close | Advance | Splice _ -> None)
  | Some _ | None -> None

(* The event that the next wrapper of the event at [i] goes on: [i], or the
   last of the wrappers it has. *)
let rec outermost st i =
  match wrapper st i with Some w -> outermost st w | None -> i

(* No event moves: the new node's [Wrap] is appended, and the event it goes on
   is told where. *)
let open_before st (m : mark) : mark =
  let n = Dynarray.length st.events in
  if m = n then open_ st
  else
    let wraps = outermost st m in
    emit st (Wrap { kind = None; wraps });
    Dynarray.set st.wrappers wraps (Some n);
    n

let close st (m : mark) kind : mark =
  (match Dynarray.get st.events m with
  | Open _ -> Dynarray.set st.events m (Open (Some kind))
  | Wrap { wraps; kind = _ } ->
      Dynarray.set st.events m (Wrap { kind = Some kind; wraps })
  | Close | Advance | Splice _ -> invalid_arg "Machinery.close: not a node");
  emit st Close;
  m

let finish st m kind = ignore (close st m kind)
let mark st : mark = Dynarray.length st.events

let leaf st kind =
  let m = open_ st in
  advance st;
  close st m kind

(* The nodes and tokens that the events from [from] on make, the first of
   their tokens being at the position [first]. *)
let children_from st ~from ~first =
  let stack = ref [] and pos = ref first and top = ref [] in
  let push child =
    match !stack with
    | (kind, children) :: rest -> stack := (kind, child :: children) :: rest
    | [] -> top := child :: !top
  in
  let open_node = function
    | Some kind -> stack := (kind, []) :: !stack
    | None -> invalid_arg "Machinery.children_from: a node was not closed"
  in
  let close_node () =
    match !stack with
    | (kind, children) :: rest ->
        stack := rest;
        push (C.Tree { C.kind; children = List.rev children })
    | [] -> invalid_arg "Machinery.children_from: a Close with no node open"
  in
  (* The wrappers of an event open before it, the last one first. *)
  let rec open_wrappers i =
    match wrapper st i with
    | None -> ()
    | Some w -> (
        open_wrappers w;
        match Dynarray.get st.events w with
        | Wrap { kind; wraps = _ } -> open_node kind
        | Open _ | Close | Advance | Splice _ -> ())
  in
  let replay = function
    | Open kind -> open_node kind
    | Wrap _ -> ()
    | Close -> close_node ()
    | Advance ->
        push (C.Token st.tokens.(!pos));
        incr pos
    | Splice { children; tokens } ->
        List.iter push children;
        pos := !pos + tokens
  in
  for i = from to Dynarray.length st.events - 1 do
    match Dynarray.get st.events i with
    | Wrap _ -> ()
    | (Open _ | Close | Advance | Splice _) as event ->
        open_wrappers i;
        replay event
  done;
  List.rev !top

let build st =
  match children_from st ~from:0 ~first:0 with
  | [ C.Tree tree ] -> tree
  | [] | [ C.Token _ ] | _ :: _ :: _ ->
      invalid_arg "Machinery.build: the events do not make one tree"

(* The event a node starts at: for a wrapper, the one it was put on. *)
let rec start st (m : mark) =
  if m < Dynarray.length st.events then
    match Dynarray.get st.events m with
    | Wrap { wraps; kind = _ } -> start st wraps
    | Open _ | Close | Advance | Splice _ -> m
  else m

(* The position of the first token read after a mark. *)
let token_at st (m : mark) =
  let tokens = ref 0 in
  for i = start st m to Dynarray.length st.events - 1 do
    match Dynarray.get st.events i with
    | Advance -> incr tokens
    | Splice { tokens = n; children = _ } -> tokens := !tokens + n
    | Open _ | Wrap _ | Close -> ()
  done;
  st.pos - !tokens

let checkpoint st =
  {
    saved_pos = st.pos;
    saved_events = Dynarray.length st.events;
    saved_diagnostics = st.diagnostics;
    saved_fuel = st.fuel;
    saved_overflowed = st.overflowed;
    saved_floor = st.floor;
  }

let rollback st cp =
  st.pos <- cp.saved_pos;
  truncate st cp.saved_events;
  st.diagnostics <- cp.saved_diagnostics;
  st.fuel <- cp.saved_fuel;
  st.overflowed <- cp.saved_overflowed;
  st.floor <- cp.saved_floor

let with_speculation st speculation f =
  let saved = st.speculation in
  st.speculation <- speculation;
  Fun.protect ~finally:(fun () -> st.speculation <- saved) f

(* An attempt remembers what held outside it. *)
let speculating st f =
  let outside = st.speculation and before = st.enclosing in
  let restore () =
    st.speculation <- outside;
    st.enclosing <- before
  in
  st.enclosing <- outside;
  st.speculation <- Speculating;
  Fun.protect ~finally:restore f

type 'a attempted = Succeeded of 'a | Stopped_at of int

let attempt_at st f =
  let cp = checkpoint st in
  match speculating st f with
  | Some result -> Succeeded result
  | None ->
      let reached = st.pos in
      rollback st cp;
      Stopped_at reached
  | exception Backtrack reached ->
      rollback st cp;
      Stopped_at reached

let attempt st f =
  match attempt_at st f with
  | Succeeded result -> Some result
  | Stopped_at _ -> None

let reporting st =
  match st.speculation with
  | Reporting -> true
  | Speculating | Shielded -> false

let commit st =
  match st.speculation with
  | Speculating -> st.speculation <- st.enclosing
  | Shielded | Reporting -> ()

let shield st f =
  match st.speculation with
  | Speculating -> with_speculation st Shielded f
  | Shielded | Reporting -> f ()

let replay st children ~stop =
  emit st (Splice { children; tokens = stop - st.pos });
  st.pos <- stop;
  refuel st

(* The events of what was just parsed are built into nodes, which take their
   place, so that keeping what is nested costs nothing more. *)
let remember st memo ~first ~from =
  let children = children_from st ~from ~first in
  let stop = st.pos in
  truncate st from;
  st.pos <- first;
  replay st children ~stop;
  Positions.replace memo first (Parsed { children; stop })

(* Shielded, so that an error always ends it and the result holds wherever
   it is asked for again: [commit] in an attempt inside it goes back to the
   shield, so nothing is reported in here. *)
let speculate st memo f =
  let first = st.pos and from = Dynarray.length st.events in
  match shield st f with
  | () -> remember st memo ~first ~from
  | exception Backtrack reached ->
      Positions.replace memo first (Failed { reached });
      raise (Backtrack reached)

let memo_of st = function
  | Bracketed_expr -> st.memo.bracketed_exprs
  | Index_or_bound -> st.memo.indexes_or_bounds

let memoised st rule f =
  let memo = memo_of st rule in
  match (Positions.find_opt memo st.pos, st.speculation) with
  | Some (Parsed { children; stop }), (Reporting | Speculating | Shielded) ->
      replay st children ~stop
  | Some (Failed { reached }), (Speculating | Shielded) ->
      raise (Backtrack reached)
  | (Some (Failed _) | None), Reporting -> f ()
  | None, (Speculating | Shielded) -> speculate st memo f

let pp_described ppf : Token.kind -> unit = function
  | Token.Eof -> Format.pp_print_string ppf "the end of the file"
  | Token.Ident (Name s) as k when Token.is_keyword_name k ->
      Format.fprintf ppf "the name `%s`" s
  | k -> Format.fprintf ppf "`%a`" Token.pp_kind k

let describe = Format.asprintf "%a" pp_described

(* A second error about the same tokens is dropped, so a missing piece that
   several rules notice is reported once. *)
let report st ~about diagnostic =
  match st.speculation with
  | Speculating | Shielded -> raise (Backtrack st.pos)
  | Reporting -> (
      match st.diagnostics with
      | { about = last; diagnostic = _ } :: _ when Span.equal last about -> ()
      | _ -> st.diagnostics <- { about; diagnostic } :: st.diagnostics)

let error_at ?label ?notes ?related st span message =
  report st ~about:span (Diagnostic.error ?label ?notes ?related span message)

let error ?label ?notes ?related st message =
  error_at ?label ?notes ?related st (current st).span message

let expected ?notes ?related st what =
  error ?notes ?related st
    ~label:(Format.asprintf "expected %s here" what)
    (Format.asprintf "expected %s, found %a" what pp_described (nth st 0))

let is_keyword = Token.is_keyword

(* Where a name was expected and a keyword found, how to make it a name. *)
let raw_identifier_note (k : Token.kind) =
  if is_keyword k then
    [
      Format.asprintf
        "to use %a as a name, write it in backticks, as a raw identifier"
        pp_described k;
    ]
  else []

let expected_name st what =
  expected ~notes:(raw_identifier_note (nth st 0)) st what

let not_supported_yet st =
  error st ~label:"not supported yet"
    (Format.asprintf "%a is not supported yet" pp_described (nth st 0))

let eat st k =
  if at st k then (
    advance st;
    true)
  else false

let expect ?what st k =
  if not (eat st k) then
    expected st (match what with Some w -> w | None -> describe k)

(* The bracket that what follows must be in. *)
let expected_opening st k = expected st (describe k)
let expected_member_name st = expected_name st "a member name"
let expected_eq st = expected st "`=`"

let skip_expected st what =
  let m = open_ st in
  expected st what;
  advance st;
  finish st m C.ErrorTree

let skip_expected_name st what =
  let m = open_ st in
  expected_name st what;
  advance st;
  finish st m C.ErrorTree

let span_of st { first; last } =
  Span.make st.tokens.(first).span.start
    st.tokens.(max first (last - 1)).span.stop

(* The tokens of a range as they are written, with one space wherever the
   source has something between two of them. *)
let pp_spelled st ppf { first; last } =
  for i = first to last - 1 do
    let t = st.tokens.(i) in
    (match t.spacing with
    | Spaced when i > first -> Format.pp_print_char ppf ' '
    | Spaced | Joined -> ());
    Token.pp_spelling ppf t.kind
  done

let spelled st = Format.asprintf "%a" (pp_spelled st)

let is_ident : Token.kind -> bool = function
  | Token.Ident _ -> true
  | _ -> false

let is_string : Token.kind -> bool = function
  | Token.String _ -> true
  | _ -> false

let basic_type_keyword : Token.kind -> bool = function
  | Token.Void | Char | Short | Int | Long | Float | Double | Signed | Unsigned
  | Bool | Complex | Imaginary | Decimal32 | Decimal64 | Decimal128 ->
      true
  | _ -> false

let qualifier_first : Token.kind -> bool = function
  | Token.Const | Volatile | Restrict | Atomic -> true
  | _ -> false

let storage_first k =
  match Token.classify k with
  | Keyword_token Storage_specifier -> true
  | Keyword_token (Type_qualifier | Other_keyword)
  | Name_token | Constant_token | Macro_token | Punctuator_token | End_token ->
      false

(* What starts a type and nothing else. *)
let type_only_first : Token.kind -> bool = function
  | Token.Struct | Union | Enum | Typeof | Typeof_unqual | Bitint -> true
  | k -> basic_type_keyword k || qualifier_first k

let type_first k = is_ident k || type_only_first k

let literal_first : Token.kind -> bool = function
  | Token.Int_const _ | Float_const _ | Char_const _ | String _ | True | False
  | Nullptr ->
      true
  | _ -> false

let expr_first : Token.kind -> bool = function
  | Token.Ident _ | LParen | LBrace | PlusPlus | MinusMinus | Amp | Star | Plus
  | Minus | Tilde | Bang | Sizeof | Alignof | Generic | Macro_name _ ->
      true
  | k -> literal_first k

let stmt_end : Token.kind -> bool = function
  | Token.Semi | RBrace | Eof -> true
  | _ -> false

(* A keyword that starts a declaration or a statement and nothing else, where
   skipping stops so that what it starts is still parsed. *)
let recovery_keyword : Token.kind -> bool = function
  | Token.Type | Static_assert | Module | Typedef | Static | Extern | Constexpr
  | Thread_local | Register | Inline | Return | If | Switch | While | Do | For
  | Break | Continue | Goto | Defer | Fallthrough | Case | Default ->
      true
  | _ -> false

let case_label_first : Token.kind -> bool = function
  | Token.Case | Default -> true
  | _ -> false

let list_recovery : Token.kind -> bool = function
  | Token.RParen | RBracket | LBrace | Eq -> true
  | k -> stmt_end k || recovery_keyword k

let closing_bracket : Token.kind -> bool = function
  | Token.RParen | RBracket | RBrace -> true
  | _ -> false

let closer : Token.kind -> Token.kind option = function
  | Token.LParen -> Some Token.RParen
  | LBracket -> Some Token.RBracket
  | LBrace -> Some Token.RBrace
  | _ -> None

(* Skipping keeps the closing brackets it is waiting for, innermost first. *)

(* What is left open after a closing bracket. One that closes none of the
   open brackets is [None]. A bracket left open inside the one it closes is
   given up. *)
let rec close_bracket k = function
  | [] -> None
  | expected :: outer ->
      if k = expected then Some outer else close_bracket k outer

(* A keyword that starts a declaration or a statement cannot be inside
   parentheses, so one there shows they were not closed. Square brackets can
   hold one, as [[[fallthrough]]] does. *)
let unclosed_before k = function
  | Token.RParen :: _ -> recovery_keyword k
  | _ -> false

(* Skip to a token that [stop] holds for and that is not inside brackets
   opened on the way. *)
let skip_to st ~(stop : Token.t -> bool) =
  let rec go open_ =
    let k = nth st 0 in
    match (open_, closer k) with
    | _, _ when at_eof st -> ()
    | [], _ when stop (current st) -> ()
    | _, _ when unclosed_before k open_ -> go []
    | _, Some close ->
        advance st;
        go (close :: open_)
    | _, None when closing_bracket k -> (
        match close_bracket k open_ with
        | Some outer ->
            advance st;
            go outer
        | None -> outside open_)
    | _, None ->
        advance st;
        go open_
  (* A closing bracket whose opening bracket was not skipped. *)
  and outside open_ =
    match open_ with
    | [] ->
        advance st;
        go []
    | _ :: _ -> go []
  in
  go []

let skip_until st ~stop = skip_to st ~stop:(fun t -> stop t.kind)

(* An opening bracket and everything up to the bracket that closes it. A
   closing bracket of another kind that closes nothing here is left. *)
let skip_group st =
  let rec go = function
    | [] -> ()
    | open_ when at_eof st || unclosed_before (nth st 0) open_ -> ()
    | open_ -> (
        let k = nth st 0 in
        match (closer k, closing_bracket k) with
        | Some close, _ ->
            advance st;
            go (close :: open_)
        | None, true ->
            close_bracket k open_
            |> Option.iter (fun outer ->
                advance st;
                go outer)
        | None, false ->
            advance st;
            go open_)
  in
  match closer (nth st 0) with
  | Some close ->
      advance st;
      go [ close ]
  | None -> ()

let previous_token st = if st.pos = 0 then None else Some st.tokens.(st.pos - 1)

let at_line_start st =
  match previous_token st with
  | Some previous -> at_eof st || (current st).line > previous.line
  | None -> false

(* Whether the current token starts a line further to the right than the
   token at a position does: by its layout, a part of what starts there. *)
let indented_past st position =
  at_line_start st
  && (not (at_eof st))
  && (current st).col > st.tokens.(position).col

(* Whether the current token is on the line of the token before it, or starts
   a line at least as far to the right as the token at a position does: by
   its layout, it goes with what starts there. *)
let continues_from st position =
  (not (at_line_start st)) || (current st).col >= st.tokens.(position).col

(* The closing brackets of the brackets the current token is inside,
   innermost first. Only used once an error has been reported, as it reads
   back to the start of the file. *)
let enclosing_closers st =
  let rec go i pending found =
    if i < 0 then List.rev found
    else
      let k = st.tokens.(i).kind in
      match (closer k, closing_bracket k) with
      | Some close, _ -> (
          match close_bracket close pending with
          | Some outer -> go (i - 1) outer found
          | None -> go (i - 1) [] (close :: found))
      | None, true -> go (i - 1) (k :: pending) found
      | None, false -> go (i - 1) pending found
  in
  go (st.pos - 1) [] []

(* A closing bracket that closes nothing the current token is inside. *)
let at_stray_closer st =
  let k = nth st 0 in
  closing_bracket k && not (List.mem k (enclosing_closers st))

(* The [)] or []] of a bracket the current token is inside: it belongs to
   what is around, and is not skipped with what is in the way. A [}] is left
   to [at_statement_end]. *)
let at_enclosing_closer st =
  match nth st 0 with
  | Token.RParen | RBracket -> not (at_stray_closer st)
  | _ -> false

let enclosing_brace st =
  let rec go i depth =
    if i < 0 then None
    else
      match (st.tokens.(i).kind, depth) with
      | Token.LBrace, 0 -> Some st.tokens.(i)
      | Token.LBrace, _ -> go (i - 1) (depth - 1)
      | Token.RBrace, _ -> go (i - 1) (depth + 1)
      | _ -> go (i - 1) depth
  in
  go (st.pos - 1) 0

(* A [}] in the middle of a line, when the brace it would close was opened on
   an earlier line: more likely a slip than the end of the block. Only used
   once an error has been reported. *)
let at_stray_brace st =
  at st Token.RBrace
  && (not (at_line_start st))
  &&
  match enclosing_brace st with
  | Some opening -> opening.line < (current st).line
  | None -> true

(* Where a declaration or statement that has gone wrong ends. *)
let at_statement_end st = stmt_end (nth st 0) && not (at_stray_brace st)

(* Skip the rest of a declaration or statement: to a [;] or [}] that is not
   inside brackets, to a keyword that starts a declaration or statement, or
   to the end of the line, so that what is on the next line is parsed. *)
let skip_to_end st =
  let line = (current st).line in
  skip_to st ~stop:(fun t ->
      at_statement_end st || recovery_keyword t.kind || t.line > line)

(* The current token and the tokens after it on its line, up to one that
   [stop] holds for. *)
let skip_line st ~stop =
  let line = (current st).line in
  advance st;
  while
    (not (at_eof st)) && (current st).line = line && not (stop (nth st 0))
  do
    advance st
  done

(* Skip the current token in an error tree, with the rest of what it starts: a
   bracket's contents, or the tokens up to the end of the declaration or
   statement. *)
let stray_at st m =
  (match nth st 0 with
  | Token.LBrace ->
      skip_group st;
      ignore (eat st Token.Semi)
  | Token.Semi -> advance st
  | Token.RBrace ->
      advance st;
      ignore (eat st Token.Semi)
  | _ ->
      advance st;
      skip_to_end st;
      ignore (eat st Token.Semi));
  finish st m C.ErrorTree

let stray st = stray_at st (open_ st)

let junk_at st m what =
  expected st what;
  stray_at st m

let junk st what = junk_at st (open_ st) what
let max_depth = 4096

let nested_too_deeply st =
  error st ~label:"nested too deeply"
    (Format.asprintf "nesting must not be more than %d levels deep" max_depth)

(* Whatever else is too deep before a level is left is one mistake. *)
let overflow st =
  if not st.overflowed then (
    nested_too_deeply st;
    st.overflowed <- true)

(* The operands beside one that was too deep are as deep, so the mistake is
   the same one until the level above the deepest is left. *)
let leave st =
  st.depth <- st.depth - 1;
  if st.depth < max_depth - 1 then st.overflowed <- false;
  if st.depth < st.floor then refuel st

(* [too_deep] must skip what it is at. *)
let nested st ~too_deep f =
  if st.depth >= max_depth then (
    overflow st;
    too_deep ())
  else (
    st.depth <- st.depth + 1;
    Fun.protect ~finally:(fun () -> leave st) f)

let element_end k = k = Token.Comma || stmt_end k || closing_bracket k

(* Up to the end of an element. A `:` ends it too, unless a `?` skipped on
   the way is waiting for it. *)
let rec skip_operand st ~conditionals =
  skip_until st ~stop:(fun k ->
      element_end k || k = Token.Question || k = Token.Colon);
  match nth st 0 with
  | Token.Question ->
      advance st;
      skip_operand st ~conditionals:(conditionals + 1)
  | Token.Colon when conditionals > 0 ->
      advance st;
      skip_operand st ~conditionals:(conditionals - 1)
  | _ -> ()

(* Skip an element of a list or an operand in an error tree: its brackets, if
   it starts with one, and what follows up to a comma, a closing bracket, a
   `:` that belongs to what is around it, or the end of the statement. *)
let skip_element st =
  let m = open_ st in
  skip_group st;
  skip_operand st ~conditionals:0;
  close st m C.ErrorTree

(* A missing [;] is about the token found in its place, and is shown where it
   belongs: after the last token of the line when the next token starts a
   line, and otherwise at the token found. [rule] is the message when there
   is more to say than what was found. *)
let missing_semi ?rule st =
  let message =
    match rule with
    | Some rule -> rule
    | None -> Format.asprintf "expected `;`, found %a" pp_described (nth st 0)
  in
  let label = "expected `;` here" in
  match previous_token st with
  | Some previous when at_line_start st ->
      let line_end = Span.make previous.span.stop previous.span.stop in
      report st ~about:(current st).span
        (Diagnostic.error ~label line_end message)
  | Some _ | None -> error st ~label message

(* The [;] that ends a declaration or statement. What is in the way on the
   same line is skipped. *)
let expect_semi ?rule st =
  if not (eat st Token.Semi) then (
    let line_start = at_line_start st in
    missing_semi ?rule st;
    if
      not
        (line_start || at_statement_end st
        || recovery_keyword (nth st 0)
        || at_enclosing_closer st)
    then (
      let m = open_ st in
      skip_to_end st;
      finish st m C.ErrorTree);
    if not line_start then ignore (eat st Token.Semi))

(* Whether a token that [found] holds for is further on in the line, outside
   any brackets opened before it. *)
let further_on_line st ~found =
  let line = (current st).line in
  let rec go i open_ =
    let t = token st i in
    let k = t.kind in
    match (open_, closer k) with
    | _, _ when k = Token.Eof || t.line > line -> false
    | [], _ when found k -> true
    | _, _ when recovery_keyword k -> false
    | _, Some inner -> go (i + 1) (inner :: open_)
    | _, None when closing_bracket k -> (
        match close_bracket k open_ with
        | Some outer -> go (i + 1) outer
        | None -> (not (List.mem k (Lazy.force enclosing))) && go (i + 1) [])
    | _, None -> go (i + 1) open_
  and enclosing = lazy (enclosing_closers st) in
  go 0 []

let recovers_on_line : Token.kind -> bool = function
  | Token.RParen | RBracket | RBrace -> true
  | _ -> false

(* A missing closing bracket also points at the bracket it should close. When
   the bracket is further on in the line, what is in the way is skipped, so
   that the mistake is reported once. *)
let expect_closing st k (opening : Token.t) =
  if not (eat st k) then (
    expected st (describe k)
      ~related:
        [
          (opening.span, Format.asprintf "unclosed %a" pp_described opening.kind);
        ];
    if recovers_on_line k && further_on_line st ~found:(fun found -> found = k)
    then (
      let m = open_ st in
      skip_until st ~stop:(fun found -> found = k);
      finish st m C.ErrorTree;
      advance st))

(* A bracket and everything up to the bracket that closes it, brackets inside
   it matched by kind. A closing bracket of the wrong kind is reported and
   left. *)
let balanced st =
  let rec go = function
    | [] -> ()
    | (close, opening) :: outer as stack -> (
        let k = nth st 0 in
        match closer k with
        | _ when k = close ->
            advance st;
            go outer
        | Some inner ->
            let opening = current st in
            advance st;
            go ((inner, opening) :: stack)
        | None when at_eof st || closing_bracket k ->
            expect_closing st close opening
        | None ->
            advance st;
            go stack)
  in
  match closer (nth st 0) with
  | Some close ->
      let opening = current st in
      advance st;
      go [ (close, opening) ]
  | None -> ()

(* After an element that no comma follows: when the next comma or the end of
   the list is further on in the line, what is in the way is skipped and the
   comma read. *)
type resync = Resynced | Not_resynced

let skip_to_comma st ~close =
  let found k = k = Token.Comma || k = close in
  if further_on_line st ~found then (
    if not (found (nth st 0)) then (
      let m = open_ st in
      skip_until st ~stop:found;
      finish st m C.ErrorTree);
    ignore (eat st Token.Comma);
    Resynced)
  else Not_resynced

(* After what is no element, when no comma is further on in its line: the
   rest of the line is no element either. *)
let skip_rest_of_line st =
  let stop (t : Token.t) = list_recovery t.kind || t.kind = Token.Comma in
  match previous_token st with
  | Some junk when not (at_eof st || stop (current st)) ->
      let m = open_ st in
      skip_to st ~stop:(fun t -> t.line > junk.line || stop t);
      finish st m C.ErrorTree
  | Some _ | None -> ()

(* After a comma in a list that has an element after every comma: the closing
   bracket there is reported, as the comma before it is a trailing one. *)
let element_after_comma st ~close ~what = if at st close then expected st what

(* A keyword where an element should be, with the list going on after it. *)
let keyword_element st close_tok =
  is_keyword (nth st 0) && (nth st 1 = Token.Comma || nth st 1 = close_tok)

(* [elem* close] with commas between elements, after the opening bracket. *)
let delimited_after_open ?(skip = skip_expected) ?(missing_comma = Next_element)
    ?(trailing_comma = Trailing_rejected) st ~opening ~close:close_tok ~first
    ~what elem =
  let after_comma () =
    match trailing_comma with
    | Trailing_rejected -> element_after_comma st ~close:close_tok ~what
    | Trailing_allowed -> ()
  in
  let rec go () =
    if at st close_tok || at_eof st then ()
    else if first (nth st 0) then (
      elem st;
      if at st close_tok then ()
      else if eat st Token.Comma then (
        after_comma ();
        go ())
      else (
        expected st (Format.asprintf "`,` or %a" pp_described close_tok);
        match missing_comma with
        | Next_element -> after_resync (skip_to_comma st ~close:close_tok)
        | End_of_list -> ()))
    else if
      list_recovery (nth st 0)
      && not (keyword_element st close_tok || at_stray_closer st)
    then ()
    else (
      skip st what;
      after_junk (skip_to_comma st ~close:close_tok);
      go ())
  and after_resync = function Resynced -> go () | Not_resynced -> ()
  and after_junk = function
    | Resynced -> ()
    | Not_resynced -> skip_rest_of_line st
  in
  go ();
  expect_closing st close_tok opening

let delimited ?skip ?missing_comma ?trailing_comma ?(emptiness = May_be_empty)
    st ~close ~first ~what elem =
  let opening = current st in
  advance st;
  (match emptiness with
  | Not_empty -> if at st close then expected st what
  | May_be_empty -> ());
  delimited_after_open ?skip ?missing_comma ?trailing_comma st ~opening ~close
    ~first ~what elem

(* [name], [m::name]. A [::] that no name follows is left alone. *)
let path st =
  let m = open_ st in
  advance st;
  while at st Token.ColonColon && is_ident (nth st 1) do
    advance_n st 2
  done;
  finish st m C.Path
