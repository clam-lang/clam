type guarded = { incomparable : Incomparable.t; name : string }
type around = Plain | Holds of guarded list

let named name = { incomparable = Incomparable.make (); name }

let print compare_them =
  match compare_them () with
  | answer -> Printf.printf "%b\n" answer
  | exception Invalid_argument reason -> print_endline reason

let%expect_test "what has it in it cannot be compared" =
  let a = named "a" in
  print (fun () -> a = named "a");
  print (fun () -> a = a);
  print (fun () -> a <> named "b");
  print (fun () -> Stdlib.compare a (named "a") = 0);
  print (fun () -> Some (Holds [ a ]) = Some (Holds [ named "a" ]));
  print (fun () -> List.sort_uniq Stdlib.compare [ a; named "b" ] = []);
  [%expect
    {|
    compare: abstract value
    compare: abstract value
    compare: abstract value
    compare: abstract value
    compare: abstract value
    compare: abstract value
    |}]

(* These do not get to the field. *)
let%expect_test "what differs before it, and one value in memory" =
  let a = named "a" in
  print (fun () -> Holds [ a ] = Plain);
  print (fun () -> Holds [ a ] = Holds []);
  print (fun () -> Stdlib.compare a a = 0);
  [%expect {|
    false
    false
    true
    |}]

let%expect_test "it can be written and read" =
  let a = named "a" in
  let read : guarded = Marshal.from_string (Marshal.to_string a []) 0 in
  print_endline read.name;
  print (fun () -> read = a);
  [%expect {|
    a
    compare: abstract value
    |}]
