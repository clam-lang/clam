(* `write` prints a value with an [Incomparable.t] in it, as [Marshal] writes it.
   `read` reads that from its input, before it makes one itself. *)

let named name = (Incomparable.make (), name)

let read () =
  let read : Incomparable.t * string = Marshal.from_channel stdin in
  let _, name = read in
  print_endline name;
  match read = named name with
  | answer -> Printf.printf "%b\n" answer
  | exception Invalid_argument reason -> print_endline reason

let () =
  set_binary_mode_in stdin true;
  set_binary_mode_out stdout true;
  match Sys.args with
  | [ "write" ] -> Marshal.to_channel stdout (named "a") []
  | [ "read" ] -> read ()
  | _ -> failwith "usage: other_process write|read"
