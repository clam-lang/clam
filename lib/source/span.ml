type t = { start : Offset.t; stop : Offset.t }

let make start stop = { start; stop }
let equal a b = Offset.equal a.start b.start && Offset.equal a.stop b.stop

let compare a b =
  match Offset.compare a.start b.start with
  | 0 -> Offset.compare a.stop b.stop
  | order -> order

module Set = Set.Make (struct
  type nonrec t = t

  let compare = compare
end)

module Map = Map.Make (struct
  type nonrec t = t

  let compare = compare
end)

let contains { start; stop } offset =
  Offset.compare start offset <= 0 && Offset.compare offset stop < 0

let text src { start; stop } =
  String.slice ~start:(Offset.to_int start) ~stop:(Offset.to_int stop) src

let pp ppf { start; stop } =
  Format.fprintf ppf "%a..%a" Offset.pp start Offset.pp stop
