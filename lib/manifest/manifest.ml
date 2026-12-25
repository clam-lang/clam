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
end

type package = { name : Name.t }
type t = { package : package }
type error = Decode.error

let pp_error = Decode.pp_error
let file_name = "clam.toml"

let package =
  let open Decode in
  table
    (let+ name = required "name" (text ~rule:Name.rule Name.of_string) in
     { name })

let manifest =
  let open Decode in
  table
    (let+ package = required "package" package in
     { package })

let parse = Decode.run manifest

let print { package = { name } } =
  Format.asprintf {|[package]
name = "%s"
|} name
