type record =
  | Tag of string
  | Untagged of {
      file : Path.t option;
      offset : Source.Offset.t;
      name : string option;
    }
  | Inside of { parent : record; index : int }

type usable = Everywhere | Not_in_constant

type t =
  | Linked of string
  | Evaluated of { name : string; headers : C_include.t }
  | Typedef of { name : string; headers : C_include.t }
  | Constant of { name : string; ty : string; value : string; usable : usable }

let compare = Stdlib.compare
let compare_record = Stdlib.compare

let rec pp_record ppf = function
  | Tag tag -> Format.fprintf ppf "tag %s" tag
  | Untagged { file; offset; name = _ } ->
      Format.fprintf ppf "%a:%a" Format.pp_print_string
        (file
        |> Option.and_then Path.file_name
        |> Option.value ~default:"<no file>")
        Source.Offset.pp offset
  | Inside { parent; index } ->
      Format.fprintf ppf "%a.%d" pp_record parent index
