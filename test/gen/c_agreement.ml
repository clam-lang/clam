module Names = Map.Make (String)
module Members = Map.Make (String)

(* `struct clam_lib_Total` for the line that defines it. The compiler writes each
   definition on a line of its own. *)
let defined_by line =
  match String.split_on_char ' ' line with
  | (("struct" | "union") as kind) :: name :: "{" :: _ ->
      Some (kind ^ " " ^ name)
  | _ -> None

(* [definition] without what its pointers point to:

     struct user_Holder { struct lib_Total* clam_0; int clam_1; };
     struct user_Holder {* clam_0; int clam_1; }; *)
let without_pointees definition =
  let without_pointee member =
    match String.rindex_opt member '*' with
    | Some last -> String.drop last member
    | None -> member
  in
  match String.index_opt definition '{' with
  | None -> definition
  | Some brace ->
      let members = String.drop (brace + 1) definition in
      String.take (brace + 1) definition
      ^ (String.split_on_char ';' members
        |> List.map without_pointee |> String.concat ";")

let add_line definitions line =
  match defined_by line with
  | None -> definitions
  | Some name ->
      Names.update name
        (fun known ->
          Option.value known ~default:Members.empty
          |> Members.add (without_pointees line) line
          |> Option.some)
        definitions

let disagreements files =
  List.concat_map (String.split_on_char '\n') files
  |> List.fold ~init:Names.empty add_line
  |> Names.bindings
  |> List.concat_map (fun (_, definitions) ->
      if Members.cardinal definitions > 1 then
        List.map (fun (_, line) -> line) (Members.bindings definitions)
      else [])
