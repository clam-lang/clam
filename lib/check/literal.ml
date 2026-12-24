type t = Value of int | Too_large | Suffixed of string | Not_implemented

let is_digit = function '0' .. '9' -> true | _ -> false

let is_hex_digit = function
  | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true
  | _ -> false

(* The number of characters from the start that [f] holds for. *)
let prefix_length f text =
  let rec go i =
    if i < String.length text && f text.[i] then go (i + 1) else i
  in
  go 0

let without_separators text =
  text |> String.split_on_char '\'' |> String.concat ""

(* The radix as OCaml writes it, the characters that can be digits, and what
   follows the radix's prefix. *)
let radix text =
  match
    String.lowercase_ascii (String.take (min 2 (String.length text)) text)
  with
  | "0x" -> ("0x", is_hex_digit, String.drop 2 text)
  | "0b" -> ("0b", is_digit, String.drop 2 text)
  | _ when String.length text > 1 && text.[0] = '0' && is_digit text.[1] ->
      ("0o", is_digit, String.drop 1 text)
  | _ -> ("", is_digit, text)

let split text =
  let radix, is_digit, rest = radix (without_separators text) in
  let length = prefix_length is_digit rest in
  ( Format.asprintf "%s%s" radix (String.take length rest),
    String.drop length rest )

let integer text =
  match split text with
  | digits, "" ->
      int_of_string_opt digits
      |> Option.fold ~none:Too_large ~some:(fun value ->
          if value < 0 then Too_large else Value value)
  | _, suffix -> Suffixed suffix

let escape = function
  | 'n' -> Some '\n'
  | 't' -> Some '\t'
  | 'r' -> Some '\r'
  | '0' -> Some '\000'
  | ('\\' | '\'' | '"') as c -> Some c
  | _ -> None

let character text =
  match List.of_seq (String.to_seq text) with
  | [ '\''; c; '\'' ] when Char.code c < 128 -> Value (Char.code c)
  | [ '\''; '\\'; c; '\'' ] ->
      escape c
      |> Option.fold ~none:Not_implemented ~some:(fun c -> Value (Char.code c))
  | _ -> Not_implemented
