type t = { root : Path.t; manifest : Manifest.t }

type error =
  | Not_in_a_package of Path.t
  | Invalid_manifest of { path : Path.t; reason : Manifest.error }

let main_file = Path.of_string "src/main.clm"
let manifest_in directory = Path.(directory / Manifest.file_name)

let rec root_of directory =
  if Fs.exists (manifest_in directory) then Some directory
  else Path.parent directory |> Option.and_then root_of

let load root =
  let path = manifest_in root in
  match Manifest.parse (Fs.read path) with
  | Ok manifest -> Ok { root; manifest }
  | Error reason -> Error (Invalid_manifest { path; reason })

let find ~from =
  match root_of from with
  | Some root -> load root
  | None -> Error (Not_in_a_package from)

let pp_error ppf = function
  | Not_in_a_package directory ->
      Format.fprintf ppf
        "cannot find `%s` in `%a` or any directory above it\n\
        \    = help: name a file to build, or create a package with `clam init`"
        Manifest.file_name Path.pp directory
  | Invalid_manifest { path; reason } ->
      Format.fprintf ppf "%a: %a" Path.pp path Manifest.pp_error reason
