(* `CLAM_TEXT_OF(M)` is the expansion of `M` as a string literal. The arguments
   of the first are expanded before the second makes them text: with only the
   second, it would be the text "M". *)
let text_macros =
  {|#define CLAM_TEXT_OF(...) CLAM_TEXT(__VA_ARGS__)
#define CLAM_TEXT(...) #__VA_ARGS__
|}

let value_name = Format.asprintf "clam_value_%d"

(* The variable has a name that no header has: in `int value = (value);` the
   second one is the first. *)
let value_probe i name =
  Format.asprintf
    "__attribute__((unavailable)) void %s(void) { __auto_type clam_value = \
     (%s); }\n"
    (value_name i) name

(* The type of the variable is a pointer, as a struct can be one that C only
   declares. *)
let type_probe i text = value_probe i (Format.asprintf "(%s*)0" text)
let expansion_name = Format.asprintf "clam_text_%d"

let expansion_probe =
  Format.asprintf "void %s(void) { __auto_type text = CLAM_TEXT_OF(%s); }\n"

(* The first variable that is declared in a function. *)
let rec variable_inside cursor =
  match Clang.kind cursor with
  | Variable -> Some cursor
  | _ -> List.find_map variable_inside (Clang.children cursor)

let rec string_inside cursor =
  match (Clang.kind cursor, Clang.children cursor) with
  | String_literal, _ -> Some cursor
  | Wrapper, [ inner ] -> string_inside inner
  | _ -> None

let text_inside cursor =
  variable_inside cursor
  |> Option.and_then (fun variable ->
      List.find_map string_inside (Clang.children variable))

(* The bytes of a string literal as clang writes it, with its quotes. Each
   escape there is a letter or three octal digits: ["\"a\\n\\001\""] gives
   97, 10 and 1. *)
let units_written text =
  let digit c = Char.code c - Char.code '0' in
  let rec units = function
    | [] -> []
    | '\\' :: ('0' .. '3' as a) :: b :: c :: rest ->
        ((64 * digit a) + (8 * digit b) + digit c) :: units rest
    | '\\' :: escaped :: rest ->
        let unit_ =
          match escaped with
          | 'a' -> '\007'
          | 'b' -> '\b'
          | 'f' -> '\012'
          | 'n' -> '\n'
          | 'r' -> '\r'
          | 't' -> '\t'
          | 'v' -> '\011'
          | '\\' | '"' -> escaped
          | _ -> failwith "an escape that clang does not write"
        in
        Char.code unit_ :: units rest
    | c :: rest -> Char.code c :: units rest
  in
  String.sub text 1 (String.length text - 2)
  |> String.to_seq |> List.of_seq |> units

let expansion probe valid =
  String.Map.find_opt probe valid
  |> Option.and_then text_inside
  |> Option.map (fun literal ->
      Clang.name literal |> units_written |> List.map Char.chr |> List.to_seq
      |> String.of_seq)

module Lines = Set.Make (Int)

(* These are the probes that are valid, as each is a function on a line of its
   own. *)
let valid_functions ~path unit_ =
  let wrong_lines =
    Clang.errors unit_
    |> List.filter_map (fun ({ place; _ } : Clang.error) ->
        if place.file = Some path then Some place.line else None)
    |> Lines.of_list
  in
  Clang.declarations unit_
  |> List.filter (fun cursor ->
      Clang.kind cursor = Clang.Function
      &&
      let { Clang.file; line; offset = _ } = Clang.place cursor in
      file = Some path && not (Lines.mem line wrong_lines))
  |> List.map (fun cursor -> (Clang.name cursor, cursor))
  |> List.to_seq |> String.Map.of_seq
