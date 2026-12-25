module Struct_id = Symbol.Struct_id

type t =
  | Integer of Integer.t
  | Bool
  | Void
  | Pointer of t
  | Optional of t
  | Nullptr
  | Struct of Struct_id.t
  | Array of { element : t; length : int }
  | Slice of t
  | Error

type signature = { params : t list; result : t }
type field = { name : string; ty : t }
type structs = field list Struct_id.Map.t

let rec agrees a b =
  match (a, b) with
  | Error, _ | _, Error -> true
  | Integer a, Integer b -> Integer.equal a b
  | Bool, Bool | Void, Void | Nullptr, Nullptr -> true
  | Pointer a, Pointer b | Optional a, Optional b -> agrees a b
  | Struct a, Struct b -> Struct_id.equal a b
  | Array a, Array b -> a.length = b.length && agrees a.element b.element
  | Slice a, Slice b -> agrees a b
  | ( ( Integer _ | Bool | Void | Pointer _ | Optional _ | Nullptr | Struct _
      | Array _ | Slice _ ),
      _ ) ->
      false

let rec coerces ~from ~into =
  match (from, into) with
  | Pointer _, Pointer Void -> not (agrees from into)
  | Array { element; _ }, Slice into -> agrees element into
  | Nullptr, Optional (Pointer _) -> true
  | Optional from, Optional into -> coerces ~from ~into
  | _, Optional inner ->
      (not (agrees from into))
      && (agrees from inner || coerces ~from ~into:inner)
  | ( _,
      ( Integer _ | Bool | Void | Pointer _ | Nullptr | Struct _ | Array _
      | Slice _ | Error ) ) ->
      false

let is_error = function
  | Error -> true
  | Integer _ | Bool | Void | Pointer _ | Optional _ | Nullptr | Struct _
  | Array _ | Slice _ ->
      false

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
    | Optional ty | Array { element = ty; _ } -> go seen ty
    | Integer _ | Bool | Void | Pointer _ | Slice _ | Nullptr | Error -> false
  in
  go [] ty

type bracket = Fixed of int | Unknown_length

(* The brackets after an element, the outermost first, as they are written. *)
let rec bracketed = function
  | Array { element; length } ->
      let brackets, element = bracketed element in
      (Fixed length :: brackets, element)
  | Slice element ->
      let brackets, element = bracketed element in
      (Unknown_length :: brackets, element)
  | ( Integer _ | Bool | Void | Pointer _ | Optional _ | Nullptr | Struct _
    | Error ) as ty ->
      ([], ty)

let pp_bracket ppf = function
  | Fixed length -> Format.fprintf ppf "[%d]" length
  | Unknown_length -> Format.pp_print_string ppf "[]"

let pp_with pp_struct =
  let rec pp ppf = function
    | Integer ty -> Integer.pp ppf ty
    | Bool -> Format.pp_print_string ppf "bool"
    | Void -> Format.pp_print_string ppf "void"
    | Pointer ty -> Format.fprintf ppf "%a*" pp ty
    | Optional ty -> Format.fprintf ppf "%a?" pp ty
    | Nullptr -> Format.pp_print_string ppf "nullptr_t"
    | Struct id -> pp_struct ppf id
    | (Array _ | Slice _) as ty ->
        let brackets, element = bracketed ty in
        pp ppf element;
        List.iter (pp_bracket ppf) brackets
    | Error -> Format.pp_print_string ppf "<error>"
  in
  pp

let rec has_zero = function
  | Integer _ | Bool | Optional _ | Error -> true
  | Array { element; _ } -> has_zero element
  | Void | Pointer _ | Nullptr | Struct _ | Slice _ -> false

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
