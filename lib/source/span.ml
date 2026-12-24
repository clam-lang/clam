type t = { start : int; stop : int }

let make start stop = { start; stop }
let to_string { start; stop } = Printf.sprintf "%d..%d" start stop
