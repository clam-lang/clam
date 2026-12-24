type t = Int | Bool | Void | Error
type signature = { params : t list; result : t }

let agrees a b =
  match (a, b) with
  | Error, _ | _, Error -> true
  | Int, Int | Bool, Bool | Void, Void -> true
  | (Int | Bool | Void), _ -> false

let is_error = function Error -> true | Int | Bool | Void -> false
let has_unknown_params { params; _ } = List.exists is_error params

let signatures_agree a b =
  has_unknown_params a || has_unknown_params b
  || List.compare_lengths a.params b.params = 0
     && List.for_all2 agrees a.params b.params
     && agrees a.result b.result

let reconcile a b = if agrees a b then a else Error

let pp ppf t =
  Format.pp_print_string ppf
    (match t with
    | Int -> "int"
    | Bool -> "bool"
    | Void -> "void"
    | Error -> "<error>")

let pp_signature ppf { params; result } =
  let pp_sep ppf () = Format.pp_print_string ppf ", " in
  Format.fprintf ppf "%a(%a)" pp result (Format.pp_print_list ~pp_sep pp) params
