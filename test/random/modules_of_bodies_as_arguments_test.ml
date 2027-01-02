(* dune runs the tests of each file beside those of the others, so the slow ones of
   {!Modules_of_bodies} are in two files. *)

let%expect_test "a module of a functor's body as an argument" =
  Twin.compare_with_ocaml ~count:60 Modules_of_bodies.make;
  [%expect {| 33 accepted, 27 rejected |}]

let%expect_test "every two types of modules in functors' bodies" =
  (* Few programs have two arguments that are made in the same way in two places. *)
  Modules_of_bodies.check_every_two_types ~count:150;
  [%expect {| 2762 right, 23080 wrong |}]
