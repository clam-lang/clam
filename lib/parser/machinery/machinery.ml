open Source
module C = Cst

exception Stuck of string

(* Raised by [error] inside an attempt and caught by that attempt. *)
exception Backtrack

type event = Open of C.kind | Close | Advance | Attach of C.t
type mark = int

type speculation =
  | Reporting
  | Speculating  (** in an attempt: an error ends it *)
  | Shielded  (** in an attempt that [commit] must not reach *)

type state = {
  tokens : Token.t array;
  mutable pos : int;
  mutable fuel : int;
  events : event Dynarray.t;
  mutable diagnostics : Diagnostic.t list;
  mutable speculation : speculation;
}

type checkpoint = {
  saved_pos : int;
  saved_events : int;
  saved_diagnostics : Diagnostic.t list;
  saved_fuel : int;
}

type range = { first : int; last : int }
type missing_comma = Next_element | End_of_list
type emptiness = May_be_empty | Not_empty
type trailing_comma = Trailing_allowed | Trailing_rejected

let max_fuel = 256

let make tokens =
  let tokens =
    match List.rev tokens with
    | { Token.kind = Eof; _ } :: _ -> tokens
    | last :: _ -> tokens @ [ Token.eof ~line:1 ~col:0 last.span.stop ]
    | [] -> [ Token.eof ~line:1 ~col:0 0 ]
  in
  {
    tokens = Array.of_list tokens;
    pos = 0;
    fuel = max_fuel;
    events = Dynarray.create ();
    diagnostics = [];
    speculation = Reporting;
  }

let diagnostics st = List.rev st.diagnostics

(* Lookahead burns fuel; consuming a token refills it. *)

let token st k = st.tokens.(min (st.pos + k) (Array.length st.tokens - 1))

let nth st k =
  if st.fuel = 0 then
    raise (Stuck (Printf.sprintf "parser made no progress at token %d" st.pos));
  st.fuel <- st.fuel - 1;
  (token st k).kind

let current st = st.tokens.(st.pos)
let previous st = if st.pos = 0 then None else Some st.tokens.(st.pos - 1).kind
let position st = st.pos
let at st k = nth st 0 = k
let at_eof st = at st Token.Eof

let joined st k kind =
  let t = token st k in
  t.kind = kind && match t.spacing with Joined -> true | Spaced -> false

let advance st =
  if not (at_eof st) then (
    Dynarray.add_last st.events Advance;
    st.pos <- st.pos + 1;
    st.fuel <- max_fuel)

let advance_n st n =
  for _ = 1 to n do
    advance st
  done

(* Events *)

let open_ st : mark =
  let m = Dynarray.length st.events in
  Dynarray.add_last st.events (Open C.ErrorTree);
  m

let open_before st (m : mark) : mark =
  let n = Dynarray.length st.events in
  Dynarray.add_last st.events Close;
  for i = n - 1 downto m do
    Dynarray.set st.events (i + 1) (Dynarray.get st.events i)
  done;
  Dynarray.set st.events m (Open C.ErrorTree);
  m

let close st (m : mark) kind : mark =
  Dynarray.set st.events m (Open kind);
  Dynarray.add_last st.events Close;
  m

let finish st m kind = ignore (close st m kind)
let mark st : mark = Dynarray.length st.events

let leaf st kind =
  let m = open_ st in
  advance st;
  close st m kind

let attach st tree = Dynarray.add_last st.events (Attach tree)

let build st =
  let stack = ref [] and pos = ref 0 and result = ref None in
  let push child =
    match !stack with
    | (kind, children) :: rest -> stack := (kind, child :: children) :: rest
    | [] -> ()
  in
  Dynarray.iter
    (function
      | Open kind -> stack := (kind, []) :: !stack
      | Close -> (
          match !stack with
          | (kind, children) :: rest ->
              let tree = { C.kind; children = List.rev children } in
              stack := rest;
              if rest = [] then result := Some tree else push (C.Tree tree)
          | [] -> ())
      | Advance ->
          push (C.Token st.tokens.(!pos));
          incr pos
      | Attach tree -> push (C.Tree tree))
    st.events;
  Option.value !result ~default:{ C.kind = C.File; children = [] }

(* Backtracking *)

let checkpoint st =
  {
    saved_pos = st.pos;
    saved_events = Dynarray.length st.events;
    saved_diagnostics = st.diagnostics;
    saved_fuel = st.fuel;
  }

let rollback st cp =
  st.pos <- cp.saved_pos;
  Dynarray.truncate st.events cp.saved_events;
  st.diagnostics <- cp.saved_diagnostics;
  st.fuel <- cp.saved_fuel

let with_speculation st speculation f =
  let saved = st.speculation in
  st.speculation <- speculation;
  Fun.protect ~finally:(fun () -> st.speculation <- saved) f

let attempt st f =
  let cp = checkpoint st in
  match with_speculation st Speculating f with
  | Some _ as result -> result
  | None ->
      rollback st cp;
      None
  | exception Backtrack ->
      rollback st cp;
      None

let commit st =
  match st.speculation with
  | Speculating -> st.speculation <- Reporting
  | Shielded | Reporting -> ()

let shield st f =
  match st.speculation with
  | Speculating -> with_speculation st Shielded f
  | Shielded | Reporting -> f ()

(* Errors *)

let describe : Token.kind -> string = function
  | Token.Eof -> "the end of the file"
  | Token.Ident s as k when Token.is_keyword_name k -> "the name `" ^ s ^ "`"
  | k -> "`" ^ Token.to_string k ^ "`"

let error_at ?label ?notes ?related st span message =
  match st.speculation with
  | Speculating | Shielded -> raise Backtrack
  | Reporting -> (
      match st.diagnostics with
      | { Diagnostic.location = At sp; _ } :: _ when sp = span -> ()
      | _ ->
          st.diagnostics <-
            Diagnostic.error ?label ?notes ?related span message
            :: st.diagnostics)

let error ?label ?notes ?related st message =
  error_at ?label ?notes ?related st (current st).span message

let expected ?notes ?related st what =
  error ?notes ?related st
    ~label:(Printf.sprintf "expected %s here" what)
    (Printf.sprintf "expected %s, found %s" what (describe (nth st 0)))

let is_keyword (k : Token.kind) = Token.keyword (Token.to_string k) = Some k

(* Where a name was expected and a keyword found, how to make it a name. *)
let raw_identifier_note (k : Token.kind) =
  if is_keyword k then
    [
      Printf.sprintf
        "to use %s as a name, write it in backticks, as a raw identifier"
        (describe k);
    ]
  else []

let expected_name st what =
  expected ~notes:(raw_identifier_note (nth st 0)) st what

let not_supported_yet st =
  error st ~label:"not supported yet"
    (Printf.sprintf "%s is not supported yet" (describe (nth st 0)))

let eat st k =
  if at st k then (
    advance st;
    true)
  else false

let expect ?what st k =
  if not (eat st k) then
    expected st (match what with Some w -> w | None -> describe k)

(* A missing closing bracket also points at the bracket it should close. *)
let expect_closing st k (opening : Token.t) =
  if not (eat st k) then
    expected st (describe k)
      ~related:[ (opening.span, "unclosed " ^ describe opening.kind) ]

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

(* Token text *)

let span_of st { first; last } =
  Span.make st.tokens.(first).span.start
    st.tokens.(max first (last - 1)).span.stop

let is_word_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '`' -> true
  | _ -> false

(* The tokens of a range as they would be written, with a space only between
   two words. *)
let spelled st { first; last } =
  let buf = Buffer.create 32 in
  for i = first to last - 1 do
    let text = Token.spelling st.tokens.(i).kind in
    let n = Buffer.length buf in
    if n > 0 && is_word_char (Buffer.nth buf (n - 1)) && is_word_char text.[0]
    then Buffer.add_char buf ' ';
    Buffer.add_string buf text
  done;
  Buffer.contents buf

(* FIRST and recovery sets *)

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

let bracket_nesting : Token.kind -> int = function
  | Token.LParen | LBracket | LBrace -> 1
  | RParen | RBracket | RBrace -> -1
  | _ -> 0

let closer : Token.kind -> Token.kind option = function
  | Token.LParen -> Some Token.RParen
  | LBracket -> Some Token.RBracket
  | LBrace -> Some Token.RBrace
  | _ -> None

(* The brackets that are open, innermost first, after a closing bracket: one
   that closes none of them is [None]. A bracket left open inside the one it
   closes is given up. *)
let rec close_bracket k = function
  | [] -> None
  | expected :: outer ->
      if k = expected then Some outer else close_bracket k outer

(* Skip to a token that [stop] holds for and that is not inside brackets
   opened on the way. A closing bracket whose opening bracket was not skipped
   ends it too. *)
let skip_until st ~stop =
  let rec go open_brackets =
    let k = nth st 0 in
    match (open_brackets, closer k) with
    | _, _ when at_eof st -> ()
    | [], _ when stop k -> ()
    | _, Some close ->
        advance st;
        go (close :: open_brackets)
    | _, None when bracket_nesting k < 0 -> (
        match close_bracket k open_brackets with
        | Some outer ->
            advance st;
            go outer
        | None -> ())
    | _, None ->
        advance st;
        go open_brackets
  in
  go []

(* Skip to the next [;] or [}] that is not inside brackets, or to a keyword
   that starts a declaration or statement. *)
let skip_to_end st =
  let rec go depth =
    let k = nth st 0 in
    if
      at_eof st
      || (depth = 0 && (stmt_end k || recovery_keyword k || type_only_first k))
    then ()
    else (
      advance st;
      go (max 0 (depth + bracket_nesting k)))
  in
  go 0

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

(* Report the current token and skip it in an error tree, with the rest of
   what it starts: a bracket's contents, or the tokens up to the end of the
   declaration or statement. *)
let junk_at st m what =
  expected st what;
  let k = nth st 0 in
  advance st;
  let rec close_bracket depth =
    if depth > 0 && not (at_eof st) then (
      let k = nth st 0 in
      advance st;
      close_bracket (depth + bracket_nesting k))
  in
  (match k with
  | Token.LBrace -> close_bracket 1
  | Token.Semi | RBrace -> ()
  | _ ->
      close_bracket (bracket_nesting k);
      skip_to_end st;
      ignore (eat st Token.Semi));
  finish st m C.ErrorTree

let junk st what = junk_at st (open_ st) what

(* Skip one declaration or statement that is not parsed: through its [;], or
   through the [}] of its first block. *)
let skip_item st =
  let rec go depth =
    let k = nth st 0 in
    if at_eof st || (depth = 0 && k = Token.RBrace) then ()
    else (
      advance st;
      let depth = depth + bracket_nesting k in
      if depth = 0 && k = Token.RBrace then ignore (eat st Token.Semi)
      else if not (depth = 0 && k = Token.Semi) then go (max 0 depth))
  in
  go 0

(* The [;] that ends a declaration or statement. What is in the way is
   skipped. *)
let expect_semi st =
  if not (eat st Token.Semi) then (
    expected st "`;`";
    let k = nth st 0 in
    if not (stmt_end k || recovery_keyword k || type_only_first k) then (
      let m = open_ st in
      skip_to_end st;
      finish st m C.ErrorTree);
    ignore (eat st Token.Semi))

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
        | None when at_eof st || bracket_nesting k < 0 ->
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

(* A keyword where an element should be, with the list going on after it. *)
let keyword_element st close_tok =
  is_keyword (nth st 0) && (nth st 1 = Token.Comma || nth st 1 = close_tok)

(* [elem* close] with commas between elements, after the opening bracket. *)
let delimited_after_open ?(skip = skip_expected) ?(missing_comma = Next_element)
    ?(trailing_comma = Trailing_allowed) st ~opening ~close:close_tok ~first
    ~what elem =
  let after_comma () =
    match trailing_comma with
    | Trailing_rejected -> if at st close_tok then expected st what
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
        expected st ("`,` or " ^ describe close_tok);
        match missing_comma with Next_element -> go () | End_of_list -> ()))
    else if list_recovery (nth st 0) && not (keyword_element st close_tok) then
      ()
    else (
      skip st what;
      ignore (eat st Token.Comma);
      go ())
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

(* Shared grammar *)

(* [name], [m::name]. A [::] that no name follows is left alone. *)
let path st =
  let m = open_ st in
  advance st;
  while at st Token.ColonColon && is_ident (nth st 1) do
    advance_n st 2
  done;
  finish st m C.Path
