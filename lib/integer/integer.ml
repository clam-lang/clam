type sign = Signed | Unsigned
type rank = Char | Short | Int | Long | Long_long
type t = Plain_char of sign | Ranked of rank * sign

let int = Ranked (Int, Signed)
let size = Ranked (Long, Unsigned)

type typed_value = { ty : t; value : Z.t }

let equal (a : t) b = a = b
let sign = function Plain_char sign | Ranked (_, sign) -> sign
let rank = function Plain_char _ -> Char | Ranked (rank, _) -> rank

(* The same on every target there is: [Target]. *)
let width ty =
  match rank ty with
  | Char -> 8
  | Short -> 16
  | Int -> 32
  | Long | Long_long -> 64

let power n = Z.shift_left Z.one n

type range = { from : Z.t; to_ : Z.t }

let bit_field_range ty ~bits =
  match sign ty with
  | Signed ->
      let limit = power (bits - 1) in
      { from = Z.neg limit; to_ = Z.pred limit }
  | Unsigned -> { from = Z.zero; to_ = Z.pred (power bits) }

let is_in { from; to_ } value = Z.leq from value && Z.leq value to_
let values ty = bit_field_range ty ~bits:(width ty)
let min ty = (values ty).from
let max ty = (values ty).to_
let fits ty value = is_in (values ty) value
let has_all ty { from; to_ } = fits ty from && fits ty to_

let pp_range ppf { from; to_ } =
  Format.fprintf ppf "%a to %a" Z.pp_print from Z.pp_print to_

let unsigned = function
  | Plain_char _ -> Ranked (Char, Unsigned)
  | Ranked (rank, _) -> Ranked (rank, Unsigned)

let wrap ty value =
  match sign ty with
  | Signed -> Z.signed_extract value 0 (width ty)
  | Unsigned -> Z.extract value 0 (width ty)

let position = function
  | Char -> 0
  | Short -> 1
  | Int -> 2
  | Long -> 3
  | Long_long -> 4

let promoted ty =
  match rank ty with Char | Short -> int | Int | Long | Long_long -> ty

(* C's usual arithmetic conversions, C23 6.3.1.8. An unsigned type wins against
   a signed one, unless that has a higher rank and every value of the unsigned
   one. If it only has the higher rank, both become its unsigned type. *)
let common a b =
  let higher, lower =
    if position (rank a) >= position (rank b) then (a, b) else (b, a)
  in
  match (sign higher, sign lower) with
  | Unsigned, _ | Signed, Signed -> higher
  | Signed, Unsigned ->
      if has_all higher (values lower) then higher else unsigned higher

let pp_rank ppf rank =
  Format.pp_print_string ppf
    (match rank with
    | Char -> "char"
    | Short -> "short"
    | Int -> "int"
    | Long -> "long"
    | Long_long -> "long long")

let for_enumerators values =
  [
    int; Ranked (Int, Unsigned); Ranked (Long, Signed); Ranked (Long, Unsigned);
  ]
  |> List.find_opt (fun ty -> List.for_all (fits ty) values)

let for_next_enumerator ty value =
  let larger = [ int; Ranked (Long, Signed) ] in
  let larger =
    match sign ty with Signed -> larger | Unsigned -> List.map unsigned larger
  in
  match List.find_opt (fun ty -> fits ty value) (ty :: larger) with
  | Some ty -> ty
  | None -> for_enumerators [ value ] |> Option.value ~default:ty

let pp ppf = function
  | Plain_char _ -> pp_rank ppf Char
  | Ranked (Char, Signed) -> Format.pp_print_string ppf "signed char"
  | Ranked (rank, Signed) -> pp_rank ppf rank
  | Ranked (rank, Unsigned) -> Format.fprintf ppf "unsigned %a" pp_rank rank
