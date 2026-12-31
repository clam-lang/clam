type input = Eio.Buf_read.t
type output = { lock : Eio.Mutex.t; flow : Eio.Flow.sink_ty Eio.Resource.t }

let input flow = Eio.Buf_read.of_flow ~max_size:max_int flow

let output flow =
  { lock = Eio.Mutex.create (); flow :> Eio.Flow.sink_ty Eio.Resource.t }

type 'a t = 'a
type env = unit
type in_channel = input
type out_channel = output

let return x = x
let failwith = failwith
let ( let+ ) x f = f x
let ( let* ) x f = f x
let ( and+ ) a b = (a, b)

(* The server is given its flows, and never asks [linol] for those of the
   process. *)
let stdin () = invalid_arg "Eio_io.stdin: the server is given its input"
let stdout () = invalid_arg "Eio_io.stdout: the server is given its output"

let read input bytes start length =
  Bytes.blit_string (Eio.Buf_read.take length input) 0 bytes start length

let read_line = Eio.Buf_read.line

let write_string { lock; flow } text =
  Eio.Mutex.use_rw ~protect:true lock (fun () -> Eio.Flow.copy_string text flow)

let write output bytes start length =
  write_string output (Bytes.sub_string bytes start length)

let fail exn backtrace = Printexc.raise_with_backtrace exn backtrace

(* A fiber that is cancelled has to stop, so that is never caught. *)
let catch f handler =
  match f () with
  | result -> result
  | exception (Eio.Cancel.Cancelled _ as cancelled) -> raise cancelled
  | exception exn -> handler exn (Printexc.get_raw_backtrace ())
