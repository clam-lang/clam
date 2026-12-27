type t = { mutable reported : Diagnostic.t list  (** the last one first *) }

let create () = { reported = [] }
let report t diagnostic = t.reported <- diagnostic :: t.reported
let report_all t = List.iter (report t)

let report_at t span diagnostic =
  Option.iter (fun span -> report t (diagnostic span)) span

let to_list t = List.rev t.reported

let collecting t f =
  let before = t.reported in
  t.reported <- [];
  Fun.protect ~finally:(fun () -> t.reported <- before) @@ fun () ->
  let result = f () in
  (result, to_list t)
