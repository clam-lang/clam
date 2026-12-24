module Struct_id = Symbol.Struct_id

type t =
  | Int
  | Bool
  | Void
  | Pointer of t
  | Optional of t
  | Nullptr
  | Struct of Struct_id.t
  | Error

type signature = { params : t list; result : t }
type field = { name : string; ty : t }
type structs = field list Struct_id.Map.t

let rec agrees a b =
  match (a, b) with
  | Error, _ | _, Error -> true
  | Int, Int | Bool, Bool | Void, Void | Nullptr, Nullptr -> true
  | Pointer a, Pointer b | Optional a, Optional b -> agrees a b
  | Struct a, Struct b -> Struct_id.equal a b
  | (Int | Bool | Void | Pointer _ | Optional _ | Nullptr | Struct _), _ ->
      false

let rec coerces ~from ~into =
  match (from, into) with
  | Pointer _, Pointer Void -> not (agrees from into)
  | Nullptr, Optional (Pointer _) -> true
  | _, Optional inner ->
      (not (agrees from into))
      && (agrees from inner || coerces ~from ~into:inner)
  | _, (Int | Bool | Void | Pointer _ | Nullptr | Struct _ | Error) -> false

let is_error = function
  | Error -> true
  | Int | Bool | Void | Pointer _ | Optional _ | Nullptr | Struct _ -> false

let has_unknown_params { params; _ } = List.exists is_error params

let signatures_agree a b =
  has_unknown_params a || has_unknown_params b
  || List.compare_lengths a.params b.params = 0
     && List.for_all2 agrees a.params b.params
     && agrees a.result b.result

let reconcile a b = if agrees a b then a else Error

let fields structs id =
  Struct_id.Map.find_opt id structs |> Option.value ~default:[]

let holds_by_value structs target ty =
  let rec go seen = function
    | Struct id when Struct_id.equal id target -> true
    | Struct id ->
        (not (List.exists (Struct_id.equal id) seen))
        && List.exists
             (fun field -> go (id :: seen) field.ty)
             (fields structs id)
    | Optional ty -> go seen ty
    | Int | Bool | Void | Pointer _ | Nullptr | Error -> false
  in
  go [] ty

let rec has_zero structs = function
  | Int | Bool | Void | Optional _ | Nullptr | Error -> true
  | Pointer _ -> false
  | Struct id ->
      fields structs id |> List.for_all (fun field -> has_zero structs field.ty)

let pp_with pp_struct =
  let rec pp ppf = function
    | Int -> Format.pp_print_string ppf "int"
    | Bool -> Format.pp_print_string ppf "bool"
    | Void -> Format.pp_print_string ppf "void"
    | Pointer ty -> Format.fprintf ppf "%a*" pp ty
    | Optional ty -> Format.fprintf ppf "%a?" pp ty
    | Nullptr -> Format.pp_print_string ppf "nullptr_t"
    | Struct id -> pp_struct ppf id
    | Error -> Format.pp_print_string ppf "<error>"
  in
  pp

let pp_name ppf id =
  Struct_id.name id
  |> Option.value ~default:"struct { ... }"
  |> Format.pp_print_string ppf

let pp = pp_with pp_name

let pp_qualified =
  pp_with (fun ppf id ->
      Format.fprintf ppf "%s::%a"
        (Symbol.Module_id.name (Struct_id.module_ id))
        pp_name id)

let pp_signature ppf { params; result } =
  let pp_sep ppf () = Format.pp_print_string ppf ", " in
  Format.fprintf ppf "%a(%a)" pp result (Format.pp_print_list ~pp_sep pp) params
