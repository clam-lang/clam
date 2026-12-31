module Names = Map.Make (String)
module Texts = Set.Make (String)

(* `struct clam_lib_Total` for the line that defines it. The compiler writes each
   definition on a line of its own. *)
let defined_by line =
  match String.split_on_char ' ' line with
  | (("struct" | "union") as kind) :: name :: "{" :: _ ->
      Some (kind ^ " " ^ name)
  | _ -> None

(* `void* clam_param_0` without its name, and without the qualifiers that are
   about the parameter itself, which C ignores in the type of a function:

     void* restrict clam_param_0     void*
     int* const clam_1_p             int*
     const int clam_1_n              int *)
let without_name param =
  let without_last_word =
    match String.rindex_opt param ' ' with
    | Some space -> String.take space param
    | None -> param
  in
  match String.rindex_opt param '*' with
  | Some last -> String.take (last + 1) param
  | None ->
      String.split_on_char ' ' without_last_word
      |> List.filter (fun word -> word <> "const" && word <> "volatile")
      |> String.concat " "

let without_names params =
  String.split_on_char ',' params
  |> List.map (fun param -> without_name (String.trim param))
  |> String.concat ", "

(* The name of the function that [line] declares or defines, and its type:

     extern int clam_lib_seen(void* );         clam_lib_seen, int(void* )
     int clam_lib_seen(void* clam_param_0)     the same

   A definition ends with its parameters, and the `{` is on the next line. *)
let function_of line =
  let in_parentheses ~after ~ending =
    match String.index_opt line '(' with
    | Some opening when String.ends_with line ~suffix:ending ->
        let before = String.slice ~start:after ~stop:opening line in
        let params =
          String.slice ~start:(opening + 1)
            ~stop:(String.length line - String.length ending)
            line
        in
        Option.map
          (fun space ->
            (String.drop (space + 1) before, String.take space before, params))
          (String.rindex_opt before ' ')
    | Some _ | None -> None
  in
  let extern = "extern " in
  let typed name result params =
    Some (name, Format.asprintf "%s %s(%s)" result name params)
  in
  if String.starts_with line ~prefix:extern then
    match in_parentheses ~after:(String.length extern) ~ending:");" with
    | Some (name, result, params) -> typed name result params
    | None -> None
  else if
    String.starts_with line ~prefix:" " || String.starts_with line ~prefix:"#"
  then None
  else
    match in_parentheses ~after:0 ~ending:")" with
    | Some (name, result, "") -> typed name result ""
    | Some (name, result, params) -> typed name result (without_names params)
    | None -> None

(* The name of the variable that [line] declares or defines, and its type:

     extern int* clam_lib_kept;                clam_lib_kept, int*
     int* clam_lib_kept = (&clam_lib_n);       the same *)
let variable_of line =
  let extern = "extern " in
  let declared =
    if String.starts_with line ~prefix:extern then
      Some (String.drop (String.length extern) line)
    else if
      String.starts_with line ~prefix:" "
      || String.starts_with line ~prefix:"static"
    then None
    else
      Option.map
        (fun equals -> String.take (equals - 1) line ^ ";")
        (String.index_opt line '=')
  in
  match declared with
  | Some declared when String.ends_with declared ~suffix:";" ->
      String.rindex_opt declared ' '
      |> Option.map (fun space ->
          let name =
            String.slice ~start:(space + 1)
              ~stop:(String.length declared - 1)
              declared
          in
          (name, Format.asprintf "%s %s" (String.take space declared) name))
  | Some _ | None -> None

(* What [line] says of a struct, a function or a variable: its name, and what is
   compared. *)
let said_by line =
  match defined_by line with
  | Some name -> Some (name, line)
  | None -> (
      match function_of line with
      | Some _ as function_ -> function_
      | None -> variable_of line)

let add_line known line =
  match said_by line with
  | None -> known
  | Some (name, text) ->
      Names.update name
        (fun known ->
          Option.value known ~default:Texts.empty
          |> Texts.add text |> Option.some)
        known

let disagreements files =
  List.concat_map (String.split_on_char '\n') files
  |> List.fold ~init:Names.empty add_line
  |> Names.bindings
  |> List.concat_map (fun (_, texts) ->
      if Texts.cardinal texts > 1 then Texts.elements texts else [])
