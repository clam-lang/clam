type whole = { value : Z.t; types : Integer.t list }
type real = { digits : string; ty : Floating.t }
type number = Whole of whole | Real of real

type t =
  | Number of number
  | Not_implemented of string
  | Wrong of Text.error
  | Malformed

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
   follows the radix's prefix. In C a number that starts with 0 is octal, which
   OCaml writes as 0o:

     0x1F      "0x"    "1F"
     017       "0o"    "17"
     42        ""      "42" *)
let radix text =
  match
    String.lowercase_ascii (String.take (min 2 (String.length text)) text)
  with
  | "0x" -> ("0x", is_hex_digit, String.drop 2 text)
  | "0b" -> ("0b", is_digit, String.drop 2 text)
  | _ when String.length text > 1 && text.[0] = '0' && is_digit text.[1] ->
      ("0o", is_digit, String.drop 1 text)
  | _ -> ("", is_digit, text)

(* The digits, as OCaml reads them, and the suffix: "0x1Fu" is "0x1F" and "u". *)
let split text =
  let radix, is_digit, rest = radix (without_separators text) in
  let length = prefix_length is_digit rest in
  ( Format.asprintf "%s%s" radix (String.take length rest),
    String.drop length rest )

type suffix = { unsigned : bool; rank : Integer.rank }

let suffix_of text =
  match String.lowercase_ascii text with
  | "" -> Some { unsigned = false; rank = Int }
  | "u" -> Some { unsigned = true; rank = Int }
  | "l" -> Some { unsigned = false; rank = Long }
  | "ul" | "lu" -> Some { unsigned = true; rank = Long }
  | "ll" -> Some { unsigned = false; rank = Long_long }
  | "ull" | "llu" -> Some { unsigned = true; rank = Long_long }
  | _ -> None

let ranks_from : Integer.rank -> Integer.rank list = function
  | Long -> [ Long; Long_long ]
  | Long_long -> [ Long_long ]
  | Char | Short | Int -> [ Int; Long; Long_long ]

(* C's table of types for a constant (6.4.4.2). One that is not decimal can be
   unsigned without a suffix that says so. *)
let types { unsigned; rank } ~decimal =
  let signs : Integer.sign list =
    match (unsigned, decimal) with
    | true, _ -> [ Unsigned ]
    | false, true -> [ Signed ]
    | false, false -> [ Signed; Unsigned ]
  in
  ranks_from rank
  |> List.concat_map (fun rank ->
      List.map (fun sign -> Integer.Ranked (rank, sign)) signs)

let is_decimal text = String.equal text "0" || text.[0] <> '0'

let integer text =
  let digits, suffix = split text in
  match (Z.of_string digits, String.lowercase_ascii suffix) with
  | exception Invalid_argument _ -> Malformed
  | _, ("wb" | "uwb" | "wbu") ->
      Not_implemented (Format.asprintf "the suffix `%s` is" suffix)
  | value, _ ->
      suffix_of suffix
      |> Option.fold ~none:Malformed ~some:(fun written ->
          let types = types written ~decimal:(is_decimal digits) in
          Number (Whole { value; types }))

(* In a hexadecimal constant an `f` before the exponent is a digit, and there is
   always an exponent. *)
let floating written ~long_double =
  let text = written |> without_separators |> String.lowercase_ascii in
  let is_suffix c = not (is_digit c || c = '.') in
  let from_end n = String.take (String.length text - n) text in
  let real digits ty = Number (Real { digits; ty }) in
  match
    List.find_opt
      (fun suffix -> String.ends_with ~suffix text)
      [ "df"; "dd"; "dl"; "f"; "l" ]
  with
  | None when is_suffix text.[String.length text - 1] -> Malformed
  | None -> real text Double
  | Some "f" -> real (from_end 1) Float
  | Some "l" -> real (from_end 1) (Long_double long_double)
  | Some suffix ->
      let digits = String.length written - String.length suffix in
      Not_implemented
        (Format.asprintf "the suffix `%s` is" (String.drop digits written))

let integer_type { value; types } =
  List.find_opt (fun ty -> Integer.fits ty value) types

let character_type (prefix : Token.string_prefix) ~unit_type =
  match prefix with
  | Plain -> Integer.int
  | Utf8 | Utf16 | Utf32 | Wide -> unit_type
  | C_string -> failwith "a character constant with the prefix of a C string"

let character text ~prefix ~unit_type =
  if String.equal text "" then Malformed
  else
    match Text.single_unit (Text.width_of unit_type) text with
    | Ok unit ->
        let value = Integer.wrap unit_type (Z.of_int unit) in
        Number (Whole { value; types = [ character_type prefix ~unit_type ] })
    | Error error -> Wrong error
