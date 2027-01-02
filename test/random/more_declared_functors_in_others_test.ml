(* dune runs the tests of each file beside those of the others, so the slow ones of
   {!Declared_functors_in_others} are in two files. *)

let%expect_test "a file knows what its functors make in others" =
  Declared_functors_in_others.check_programs (List.init 25 (fun i -> 25 + i));
  [%expect {| 20 right, 5 with types that differ |}]
