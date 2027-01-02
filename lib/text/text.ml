type width = Bits8 | Bits16 | Bits32

type error =
  | Unknown_escape of string
  | Too_large of string
  | Not_a_character of string
  | Not_utf8
  | Several_characters
  | Several_units of string

let ( let* ) = Result.bind
let bits = function Bits8 -> 8 | Bits16 -> 16 | Bits32 -> 32

let width_of element =
  match Integer.width element with
  | 8 -> Bits8
  | 16 -> Bits16
  | 32 -> Bits32
  | _ -> failwith "a character of another width"

(* The units of a character, for the encoding of that width. It is written as
   bytes, with the first byte the highest, and the bytes of each unit are then
   put together. *)
let encoded width character =
  let buffer = Buffer.create 4 in
  let size =
    match width with
    | Bits8 ->
        Buffer.add_utf_8_uchar buffer character;
        1
    | Bits16 ->
        Buffer.add_utf_16be_uchar buffer character;
        2
    | Bits32 ->
        Buffer.add_int32_be buffer (Int32.of_int (Uchar.to_int character));
        4
  in
  let bytes = Buffer.contents buffer in
  let unit index =
    String.sub bytes (index * size) size
    |> String.fold_left (fun value byte -> (value lsl 8) lor Char.code byte) 0
  in
  List.init (String.length bytes / size) unit

let is_octal = function '0' .. '7' -> true | _ -> false

let is_hex = function
  | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true
  | _ -> false

(* The digits from [start], at most [limit] of them. *)
let digits is_digit ?(limit = max_int) text start =
  let rec go length =
    let index = start + length in
    if length < limit && index < String.length text && is_digit text.[index]
    then go (length + 1)
    else length
  in
  String.sub text start (go 0)

(* What one character or escape gives, and where the next starts. *)
type decoded = { units : int list; next : int }

let numeric width ~written ~next digits =
  match Z.of_string digits with
  | value when Z.numbits value <= bits width ->
      Ok { units = [ Z.to_int value ]; next }
  | _ -> Error (Too_large written)

(* `\u` and `\U`, which name a character. *)
let universal width text start ~length =
  let digits = digits is_hex ~limit:length text (start + 2) in
  let written = String.sub text start (2 + String.length digits) in
  if String.length digits < length then Error (Unknown_escape written)
  else
    let value = Z.to_int (Z.of_string ("0x" ^ digits)) in
    if Uchar.is_valid value then
      Ok
        {
          units = encoded width (Uchar.of_int value);
          next = start + 2 + length;
        }
    else Error (Not_a_character written)

(* The escape whose backslash is at [start]. *)
let escape width text start =
  let simple c = Ok { units = [ Char.code c ]; next = start + 2 } in
  let unknown length =
    let length = min length (String.length text - start) in
    Error (Unknown_escape (String.sub text start length))
  in
  if start + 1 >= String.length text then unknown 1
  else
    match text.[start + 1] with
    | ('\\' | '\'' | '"' | '?') as c -> simple c
    | 'a' -> simple '\007'
    | 'b' -> simple '\b'
    | 'f' -> simple '\012'
    | 'n' -> simple '\n'
    | 'r' -> simple '\r'
    | 't' -> simple '\t'
    | 'v' -> simple '\011'
    | '0' .. '7' ->
        let digits = digits is_octal ~limit:3 text (start + 1) in
        let next = start + 1 + String.length digits in
        numeric width ("0o" ^ digits) ~next
          ~written:(String.sub text start (next - start))
    | 'x' -> (
        match digits is_hex text (start + 2) with
        | "" -> unknown 2
        | digits ->
            let next = start + 2 + String.length digits in
            numeric width ("0x" ^ digits) ~next
              ~written:(String.sub text start (next - start)))
    | 'u' -> universal width text start ~length:4
    | 'U' -> universal width text start ~length:8
    | _ -> unknown 2

(* The character or the escape at [start]. *)
let character_at width text start =
  if text.[start] = '\\' then escape width text start
  else
    let decoded = String.get_utf_8_uchar text start in
    if Uchar.utf_decode_is_valid decoded then
      let units = encoded width (Uchar.utf_decode_uchar decoded) in
      Ok { units; next = start + Uchar.utf_decode_length decoded }
    else Error Not_utf8

let units width text =
  let rec from start =
    if start >= String.length text then Ok []
    else
      let* { units; next } = character_at width text start in
      let* rest = from next in
      Ok (units @ rest)
  in
  from 0

let single_unit width text =
  let* { units; next } = character_at width text 0 in
  match units with
  | _ when next < String.length text -> Error Several_characters
  | [ unit ] -> Ok unit
  | _ -> Error (Several_units text)

let malformed span error =
  let label, message =
    match error with
    | Unknown_escape escape ->
        ( "unknown escape sequence",
          Format.asprintf "unknown escape sequence `%s`" escape )
    | Too_large escape ->
        ( Format.asprintf "`%s` does not fit in a character of this literal"
            escape,
          "numeric escape out of range" )
    | Not_a_character escape ->
        ( Format.asprintf "`%s` is not a Unicode character" escape,
          "invalid Unicode escape" )
    | Not_utf8 -> ("invalid UTF-8", "literal is not valid UTF-8")
    | Several_characters ->
        ("more than one character", "character constant has several characters")
    | Several_units character ->
        ( Format.asprintf "`%s` does not fit in one unit of this constant"
            character,
          "character too large for its constant" )
  in
  Source.Diagnostic.error span ~label message
