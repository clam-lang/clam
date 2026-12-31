open Source

type t = On | Off

let unknown span =
  Diagnostic.error span "unknown `clam-fmt` comment"
    ~label:"expected `clam-fmt: off`"

let after_start span =
  Diagnostic.error span "`clam-fmt: off` after the start of the file"
    ~label:"not before the first token"
    ~notes:[ Help "move it to the top: it is for the whole file" ]

(* What a comment says after `clam-fmt:`, if it starts so. *)
let instruction comment =
  let inside = String.trim (String.drop 2 comment) in
  let prefix = "clam-fmt:" in
  if String.starts_with ~prefix inside then
    Some (String.trim (String.drop (String.length prefix) inside))
  else None

let is_word_character = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' -> true
  | _ -> false

let is_off instruction =
  String.starts_with ~prefix:"off" instruction
  && not (String.length instruction > 3 && is_word_character instruction.[3])

let read source (lexed : Lexer.result) =
  let start =
    match lexed.tokens with
    | first :: _ -> first.span.start
    | [] -> Offset.end_of_text source
  in
  let step (state, errors) (span : Span.t) =
    match instruction (Span.text source span) with
    | None -> (state, errors)
    | Some instruction when not (is_off instruction) ->
        (state, unknown span :: errors)
    | Some _ when Offset.compare span.start start > 0 ->
        (state, after_start span :: errors)
    | Some _ -> (Off, errors)
  in
  match List.fold ~init:(On, []) step lexed.comments with
  | state, [] -> Ok state
  | _, errors -> Error (List.rev errors)
