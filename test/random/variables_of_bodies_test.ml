(* dune runs the tests of each file beside those of the others, so the slow ones of
   {!Modules_of_bodies} are in two files. *)

let%expect_test "which variables the modules of a functor's body use" =
  Twin.compare_with_ocaml ~count:40 Modules_of_bodies.make_calls;
  [%expect {| 40 accepted, 0 rejected |}]
