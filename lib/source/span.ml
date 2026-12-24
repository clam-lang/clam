type t = { start : int; stop : int }

let make start stop = { start; stop }
let text src { start; stop } = String.slice ~start ~stop src
let pp ppf { start; stop } = Format.fprintf ppf "%d..%d" start stop
let to_string = Format.asprintf "%a" pp
