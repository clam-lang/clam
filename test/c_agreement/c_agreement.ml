module Names = Map.Make (String)
module Texts = Set.Make (String)

(* Whether [token] is a type with the alignment of a typedef of a C header, as
   `clam_aligned16_int`. *)
let is_aligned_type = String.starts_with ~prefix:"clam_aligned"

(* `struct clam_lib_Total` for the line that defines it, or `clam_aligned16_int` for
   its `typedef`. The compiler writes each definition on a line of its own. *)
let defined_by line =
  match String.split_on_char ' ' line with
  | "typedef" :: definition -> List.find_opt is_aligned_type definition
  | (("struct" | "union") as kind) :: name :: "{" :: _ ->
      Some (kind ^ " " ^ name)
  | _ -> None

let is_in_word = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
  | _ -> false

(* `int ( *clam_f)(int* )` is `int`, `(`, `*`, `clam_f`, `)`, `(`, `int`, `*` and
   `)`. *)
let tokens line =
  let add (tokens, word) c =
    let ended = if word = "" then tokens else word :: tokens in
    if is_in_word c then (tokens, word ^ String.make 1 c)
    else if c = ' ' then (ended, "")
    else (String.make 1 c :: ended, "")
  in
  let tokens, last = String.fold_left add ([], "") line in
  List.rev (if last = "" then tokens else last :: tokens)

let is_qualifier = function
  | "const" | "volatile" | "restrict" -> true
  | _ -> false

(* [before], the tokens before the name of a parameter with the last one first,
   without the qualifiers of the parameter itself. C ignores those in the type of
   a function:

     int* const clam_1_p             int*
     int ( * const clam_1_f)(int)    int ( * )(int)
     const int clam_1_n              int *)
let without_own_qualifiers before =
  let rec of_base = function
    | (("," | "(") :: _ | []) as rest -> rest
    | token :: rest when is_qualifier token -> of_base rest
    | token :: rest -> token :: of_base rest
  in
  match List.drop_while is_qualifier before with
  | "*" :: _ as pointer -> pointer
  | base -> of_base base

let without_names_of_params tokens =
  let is_param token =
    String.starts_with token ~prefix:"clam_"
    && String.length token > 5
    && match token.[5] with '0' .. '9' -> true | _ -> false
  in
  List.fold ~init:[]
    (fun before token ->
      if is_param token then without_own_qualifiers before else token :: before)
    tokens
  |> List.rev

(* The function or the variable that has the declaration: the first name of the
   compiler's that is not a type. *)
let rec declared_name = function
  | ("struct" | "union") :: _ :: rest -> declared_name rest
  | token :: rest when is_aligned_type token -> declared_name rest
  | token :: _ when String.starts_with token ~prefix:"clam_" -> Some token
  | _ :: rest -> declared_name rest
  | [] -> None

(* The declaration in [line], if it is one of a function or a variable:

     extern int clam_lib_seen(int* );          int clam_lib_seen(int* )
     int clam_lib_seen(int* clam_0_n)          the same
     int* clam_lib_kept = (&clam_lib_n);       int* clam_lib_kept

   A definition of a function ends with its parameters, and the `{` is on the next
   line. *)
let declaration_in line =
  let extern = "extern " in
  if String.starts_with line ~prefix:extern then
    if String.ends_with line ~suffix:");" && String.contains line '"' then None
    else
      Some
        (String.slice ~start:(String.length extern)
           ~stop:(String.length line - 1)
           line)
  else if
    List.exists
      (fun prefix -> String.starts_with line ~prefix)
      [ " "; "#"; "static"; "//" ]
  then None
  else
    match String.index_opt line '=' with
    | Some equals -> Some (String.take equals line)
    | None when String.ends_with line ~suffix:")" -> Some line
    | None -> None

let rec is_function ~name = function
  | token :: "(" :: _ when String.equal token name -> true
  | _ :: rest -> is_function ~name rest
  | [] -> false

(* What each type with another alignment is a `typedef` of, as `struct desc` for
   `clam_aligned16_struct_desc`. *)
let aligned_types lines =
  let add types line =
    match (defined_by line, tokens line) with
    | Some name, "typedef" :: definition when is_aligned_type name ->
        let is_before token = not (String.equal token name) in
        Names.add name (List.take_while is_before definition) types
    | _ -> types
  in
  List.fold ~init:Names.empty add lines

(* C has one type for a function that is given an `int*` and for one that is given
   a pointer to an `int` with another alignment. So a file can declare it in
   either way. A variable has its alignment from its declaration. *)
let without_alignments types tokens =
  List.concat_map
    (fun token -> Names.find_opt token types |> Option.value ~default:[ token ])
    tokens

let function_or_variable_of ~aligned_types line =
  Option.bind (declaration_in line) (fun declaration ->
      let tokens = without_names_of_params (tokens declaration) in
      declared_name tokens
      |> Option.map (fun name ->
          let compared =
            if is_function ~name tokens then
              without_alignments aligned_types tokens
            else tokens
          in
          (name, String.concat " " compared)))

(* What [line] says of a struct, a function or a variable: its name, and what is
   compared. *)
let said_by ~aligned_types line =
  match defined_by line with
  | Some name -> Some (name, line)
  | None -> function_or_variable_of ~aligned_types line

(* The initializer of a variable can need this mark, and no other file has one. *)
let without_mark line =
  let mark = "CLAM_NOESCAPE_BEGIN " in
  if String.starts_with line ~prefix:mark then
    String.slice ~start:(String.length mark) ~stop:(String.length line) line
  else line

let add_line ~aligned_types known line =
  match said_by ~aligned_types (without_mark line) with
  | None -> known
  | Some (name, text) ->
      Names.update name
        (fun known ->
          Option.value known ~default:Texts.empty
          |> Texts.add text |> Option.some)
        known

let disagreements files =
  let add_file known file =
    let lines = String.split_on_char '\n' file in
    List.fold ~init:known (add_line ~aligned_types:(aligned_types lines)) lines
  in
  List.fold ~init:Names.empty add_file files
  |> Names.bindings
  |> List.concat_map (fun (_, texts) ->
      if Texts.cardinal texts > 1 then Texts.elements texts else [])
