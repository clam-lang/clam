module Name = struct
  type t = string

  let is_letter = function 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false
  let can_follow = function '0' .. '9' | '-' | '_' -> true | c -> is_letter c

  let of_string text =
    match String.to_seq text |> Seq.uncons with
    | Some (first, rest) when is_letter first && Seq.for_all can_follow rest ->
        Some text
    | Some _ | None -> None

  let to_string name = name

  let rule =
    "a name starts with a letter, and has only letters, digits, `-`, and `_`"

  module Map = String.Map
end

(* The directory of a member. *)
module Member = struct
  let of_string text =
    let path = Path.of_string text in
    let goes_up =
      String.split_on_char '/' text |> List.exists (String.equal "..")
    in
    if String.starts_with ~prefix:"/" text || goes_up || Path.(equal path here)
    then None
    else Some path

  let rule = "a member is a directory below that of the workspace"
end

type package = { name : Name.t }
type workspace = { members : Path.t list }
type t = Package of package | Workspace of workspace
type error = Decode.error

let pp_error = Decode.pp_error
let file_name = "clam.toml"

let package =
  let open Decode in
  table
    (let+ name = required "name" (text ~rule:Name.rule Name.of_string) in
     { name })

let workspace =
  let open Decode in
  let member = text ~rule:Member.rule Member.of_string in
  table
    (let+ members = required "members" (list member) in
     { members })

let manifest =
  let open Decode in
  let package = map (fun package -> Package package) package in
  let workspace = map (fun workspace -> Workspace workspace) workspace in
  table (one_of [ ("package", package); ("workspace", workspace) ])

let parse = Decode.run manifest

let print { name } = Format.asprintf {|[package]
name = "%s"
|} name
