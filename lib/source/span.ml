type t = { start : int; stop : int }

let make start stop = { start; stop }
let text src { start; stop } = String.slice ~start ~stop src
let to_string { start; stop } = Printf.sprintf "%d..%d" start stop
