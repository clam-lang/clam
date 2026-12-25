type sign = Signed | Unsigned
type rank = Char | Short | Int | Long | Long_long
type t = Plain_char of sign | Ranked of rank * sign

let int = Ranked (Int, Signed)
let equal (a : t) b = a = b

let all char =
  let both rank = [ Ranked (rank, Signed); Ranked (rank, Unsigned) ] in
  Plain_char char :: List.concat_map both [ Char; Short; Int; Long; Long_long ]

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

let min ty =
  match sign ty with
  | Signed -> Z.neg (power (width ty - 1))
  | Unsigned -> Z.zero

let max ty =
  match sign ty with
  | Signed -> Z.pred (power (width ty - 1))
  | Unsigned -> Z.pred (power (width ty))

let fits ty value = Z.leq (min ty) value && Z.leq value (max ty)

type range = { from : Z.t; to_ : Z.t }

let range ty ~bits =
  match sign ty with
  | Signed ->
      let limit = power (bits - 1) in
      { from = Z.neg limit; to_ = Z.pred limit }
  | Unsigned -> { from = Z.zero; to_ = Z.pred (power bits) }

let is_in { from; to_ } value = Z.leq from value && Z.leq value to_

let pp_range ppf { from; to_ } =
  Format.fprintf ppf "%a to %a" Z.pp_print from Z.pp_print to_

let unsigned = function
  | Plain_char _ -> Ranked (Char, Unsigned)
  | Ranked (rank, _) -> Ranked (rank, Unsigned)

let wrap ty value =
  match sign ty with
  | Signed -> Z.signed_extract value 0 (width ty)
  | Unsigned -> Z.extract value 0 (width ty)

let contains outer inner =
  Z.leq (min outer) (min inner) && Z.leq (max inner) (max outer)

let position = function
  | Char -> 0
  | Short -> 1
  | Int -> 2
  | Long -> 3
  | Long_long -> 4

let promoted ty =
  match rank ty with Char | Short -> int | Int | Long | Long_long -> ty

let wider a b =
  let higher, lower =
    if position (rank a) >= position (rank b) then (a, b) else (b, a)
  in
  match (sign higher, sign lower) with
  | Unsigned, _ | Signed, Signed -> higher
  | Signed, Unsigned ->
      if contains higher lower then higher else unsigned higher

let pp_rank ppf rank =
  Format.pp_print_string ppf
    (match rank with
    | Char -> "char"
    | Short -> "short"
    | Int -> "int"
    | Long -> "long"
    | Long_long -> "long long")

let for_values values =
  [
    int; Ranked (Int, Unsigned); Ranked (Long, Signed); Ranked (Long, Unsigned);
  ]
  |> List.find_opt (fun ty -> List.for_all (fits ty) values)

let for_next ty value =
  let larger = [ int; Ranked (Long, Signed) ] in
  let larger =
    match sign ty with Signed -> larger | Unsigned -> List.map unsigned larger
  in
  match List.find_opt (fun ty -> fits ty value) (ty :: larger) with
  | Some ty -> ty
  | None -> for_values [ value ] |> Option.value ~default:ty

let pp ppf = function
  | Plain_char _ -> pp_rank ppf Char
  | Ranked (Char, Signed) -> Format.pp_print_string ppf "signed char"
  | Ranked (rank, Signed) -> pp_rank ppf rank
  | Ranked (rank, Unsigned) -> Format.fprintf ppf "unsigned %a" pp_rank rank
